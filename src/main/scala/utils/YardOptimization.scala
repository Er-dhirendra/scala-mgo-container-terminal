package utils

import mgo.evolution._
import mgo.evolution.algorithm.CDGenome.DeterministicIndividual
import mgo.evolution.algorithm._
import model._

import scala.util.Random

object YardOptimization {

  def validLocations(
                      yard: Yard,
                      restrictions: List[YardRestriction],
                      request: Container
                    ): Seq[Location] = {
    for {
      (blockKey, block) <- yard.blocks.toSeq
      (bayKey, bay) <- block.bays.toSeq
      (stackKey, stack) <- bay.stacks.toSeq

      stackId = stack.stack

      restriction = restrictions.find(r =>
        r.block == block.block && r.bay == bay.bay && r.stack == stackId
      )

      if isValidStacking(stack, request, restriction)

      maxTier = restriction.map(_.maxTier).getOrElse(5)
      tier <- stack.containers.size until maxTier

    } yield Location(block.block, bay.bay, stackId, tier)
  }

  def isValidStacking(
                       stack: Stack,
                       request: Container,
                       restriction: Option[YardRestriction]
                     ): Boolean = {
    val sameType = stack.containers.forall(_.containerType == request.containerType)
    val sameSize = stack.containers.forall(_.containerSize == request.containerSize)
    val notHeavier = stack.containers.headOption.forall(_.grossWeight >= request.grossWeight)
    val maxTier = restriction.map(_.maxTier).getOrElse(5)
    val withinLimit = stack.size < maxTier

    stack.containers.isEmpty || (sameType && sameSize && notHeavier && withinLimit)
  }

  /** Calculate fitness vector for a location and container */
  def fitnessFromLocation(loc: Location, container: Container): Vector[Double] = Vector(
    loc.tier.toDouble,                          // Prefer lower tier
    calculateDistanceToGate(loc),               // Prefer closer to gate
    container.grossWeight * loc.tier.toDouble   // Penalize heavy containers being placed higher
  )

  def calculateDistanceToGate(loc: Location): Double =
    loc.block * 100.0 + loc.bay * 10.0 + loc.stack * 1.0

  def score(fitness: Vector[Double]): Double = {
    // Lower is better
    val tierWeight = 1.0
    val distanceWeight = 0.01
    val weightPenalty = 0.0001

    tierWeight * fitness(0) +
      distanceWeight * fitness(1) +
      weightPenalty * fitness(2)
  }

  def runOptimization(
                       yard: Yard,
                       restrictions: List[YardRestriction],
                       request: Container
                     ): Location = {

    val allLocations = validLocations(yard, restrictions, request)
    val locationCount = allLocations.size

    if (locationCount == 0) {
      println(s"\n❌ No valid positions found for container ${request.containerNumber}.")
      return Location(-1, -1, -1, -1)
    }

    println(s"\n🔍 Starting optimization for container:")
    println(f"   ▪ Number     : ${request.containerNumber}")
    println(f"   ▪ Type       : ${request.containerType}")
    println(f"   ▪ Size       : ${request.containerSize}")
    println(f"   ▪ GrossWeight: ${request.grossWeight}%.2f kg\n")

    println(s"✅ Found $locationCount candidate positions.")

    val fitnessFunction = (_: Vector[Double], phenotype: Vector[Int]) => {
      val idx = phenotype.head % locationCount
      val location = allLocations(idx)
      fitnessFromLocation(location, request)
    }

    val nsga2 = NSGA2(
      mu = 100,
      lambda = 100,
      fitness = fitnessFunction,
      continuous = Vector.empty,
      discrete = Vector(D(locationCount, 1))
    )

    val evolution: RunAlgorithm[NSGA2, DeterministicIndividual.Individual[Vector[Double]], CDGenome.Genome, EvolutionState[Unit]] = nsga2
      .until(afterGeneration(1000))
      .trace((_, _) => ()) // silent

    val (_, finalPopulation) = evolution.eval(new Random(42))

    val bestResult: NSGA2.Result = NSGA2
      .result(nsga2, finalPopulation)
      .minBy(res => score(res.fitness))

    val idx = bestResult.discrete.head % locationCount
    val loc = allLocations(idx)

    val fitness = bestResult.fitness

    println(s"\n🏆 Best Placement Found:")
    println(s"   📦 Container: ${request.containerNumber}")
    println(f"   📍 Location : Block ${loc.block}, Bay ${loc.bay}, Stack ${loc.stack}, Tier ${loc.tier}")
    println("   📊 Fitness Breakdown:")
    println(f"     • Tier Penalty         : ${fitness(0)}%6.2f")
    println(f"     • Distance to Gate     : ${fitness(1)}%6.2f")
    println(f"     • Weight Placement Pen.: ${fitness(2)}%6.2f")
    println(f"   📈 Total Score (Lower is Better): ${score(fitness)}%6.3f")

    loc
  }

  def printStackSnapshot(yard: Yard, loc: Location, title: String): Unit = {
    println(s"\n📦 Stack $title at Block ${loc.block}, Bay ${loc.bay}, Stack ${loc.stack}, Tier ${loc.tier}:")

    val stackOpt = for {
      block <- yard.blocks.get(s"Block-${loc.block}")
      bay   <- block.bays.get(s"Bay-${loc.bay}")
      stack <- bay.stacks.get(s"Stack-${loc.stack}")
    } yield stack

    stackOpt match {
      case Some(stack) if stack.containers.nonEmpty =>
        stack.containers.zipWithIndex.foreach { case (c, i) =>
          println(f"   ▪ Tier ${i + 1} → ${c.containerNumber}%-8s | ${c.containerType}%-7s | ${c.containerSize}%-10s | ${c.grossWeight}%.1f kg gross")
        }
      case _ =>
        println("   (Empty Stack)")
    }
  }

  def placeContainerInYard(yard: Yard, loc: Location, container: Container): Yard = {
    val blockKey = s"Block-${loc.block}"
    val bayKey = s"Bay-${loc.bay}"
    val stackKey = s"Stack-${loc.stack}"

    val updatedYard = yard.blocks.get(blockKey).flatMap { block =>
      block.bays.get(bayKey).flatMap { bay =>
        bay.stacks.get(stackKey).map { stack =>
          val updatedStack = stack.copy(containers = container :: stack.containers)
          val updatedStacks = bay.stacks + (stackKey -> updatedStack)
          val updatedBay = bay.copy(stacks = updatedStacks)
          val updatedBays = block.bays + (bayKey -> updatedBay)
          val updatedBlock = block.copy(bays = updatedBays)
          val updatedBlocks = yard.blocks + (blockKey -> updatedBlock)
          yard.copy(blocks = updatedBlocks)
        }
      }
    }

    updatedYard.getOrElse(yard) // If something went wrong, return the original yard
  }

}
