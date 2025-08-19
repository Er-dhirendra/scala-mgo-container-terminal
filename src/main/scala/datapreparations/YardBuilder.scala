package datapreparations

import model._

import scala.util.Random

object YardBuilder {

  private val random = new Random()

  def generateContainer(id: Int, cType: ContainerType, cSize: ContainerSize): Container = {
    Container(
      containerNumber = f"C$id%04d",
      grossWeight = 2200 + id % 200,
      netWeight = 2000 + id % 100,
      containerType = cType,
      containerSize = cSize,
      containerStatus = ContainerStatus.Full,
      outVesselName = None
    )
  }

  def generateStack(stackId: Int, cType: ContainerType, cSize: ContainerSize): Stack = {
    // Randomly decide partial fill: 0 (empty), 1..5 containers (partial/full)
    val maxContainers = 5
    val fillCount = random.nextInt(maxContainers + 1) // from 0 to 5 containers

    val containers = (1 to fillCount).map(i => generateContainer(stackId * 10 + i, cType, cSize)).toList
    Stack(stackId, containers)
  }

  def generateBay(bayId: Int, cType: ContainerType, cSize: ContainerSize): Bay = {
    // Randomly decide if bay is empty (no stacks at all)
    val isEmptyBay = random.nextDouble() < 0.2 // 20% bays empty
    if (isEmptyBay) {
      Bay(bayId, Map.empty)
    } else {
      val stacks = (0 until 3).map { stackId =>
        val key = s"Stack-$stackId"
        key -> generateStack(stackId, cType, cSize)
      }.filter(_._2.size > 0).toMap  // Remove empty stacks for realism
      Bay(bayId, stacks)
    }
  }

  def generateBlock(blockId: Int, cType: ContainerType): Block = {
    var bayIndex = 0
    var bayMap = Map[String, Bay]()

    while (bayIndex < 10) { // Total bay slots per block

      // Decide container size for the bay
      val cSize = if (bayIndex % 3 == 0) ContainerSize.FortyFoot
      else if (bayIndex % 5 == 0) ContainerSize.FortyFiveFoot
      else ContainerSize.TwentyFoot

      val bay = generateBay(bayIndex, cType, cSize)
      bayMap += (s"Bay-$bayIndex" -> bay)

      // 20ft uses 1 bay slot, 40/45ft take 2 slots
      bayIndex += (cSize match {
        case ContainerSize.TwentyFoot     => 1
        case ContainerSize.FortyFoot      => 2
        case ContainerSize.FortyFiveFoot  => 2
      })
    }

    Block(blockId, bayMap)
  }


  def createYard(): Yard = {
    val blocks = (0 until 3).map { blockId =>
      val key = s"Block-$blockId"
      val cType = if (blockId % 2 == 0) ContainerType.Import else ContainerType.Export
      key -> generateBlock(blockId, cType)
    }.toMap
    Yard("Testing", blocks)
  }

  def printYard(yard: Yard): Unit = {
    println(s"📦 Yard: ${yard.yardName}")

    yard.blocks.toSeq.sortBy(_._1).foreach { case (blockKey, block) =>
      println(s"  🧱 Block: $blockKey")

      block.bays.toSeq.sortBy(_._1).foreach { case (bayKey, bay) =>
        println(s"    🛤️ Bay: $bayKey")

        if (bay.stacks.isEmpty) {
          println("      (Empty bay)")
        } else {
          bay.stacks.toSeq.sortBy(_._1).foreach { case (stackKey, stack) =>
            println(s"      🧊 Stack: $stackKey (${stack.size} container(s))")

            stack.containers.zipWithIndex.foreach { case (container, tier) =>
              println(f"        ▪ Tier ${tier + 1} → ${container.containerNumber}%-8s | " +
                f"${container.containerType}%-7s | ${container.containerSize}%-10s | " +
                f"${container.grossWeight} kg gross")
            }
          }
        }
      }
    }
  }

  def applyPlacement(
                      yard: Yard,
                      container: Container,
                      loc: Location
                    ): Yard = {
    val blockKey = s"Block-${loc.block}"
    val bayKey = s"Bay-${loc.bay}"
    val stackKey = s"Stack-${loc.stack}"

    for {
      block <- yard.blocks.get(blockKey)
      bay <- block.bays.get(bayKey)
      stack <- bay.stacks.get(stackKey)
    } yield {
      println(s"\n📦 Stack BEFORE placement at $loc:")
      printStack(stack)

      // Add container on top
      val updatedStack = stack.copy(containers = container +: stack.containers)

      println(s"\n📦 Stack AFTER placement at $loc:")
      printStack(updatedStack)

      // Rebuild structures immutably
      val updatedStacks = bay.stacks.updated(stackKey, updatedStack)
      val updatedBay = bay.copy(stacks = updatedStacks)
      val updatedBays = block.bays.updated(bayKey, updatedBay)
      val updatedBlock = block.copy(bays = updatedBays)
      val updatedBlocks = yard.blocks.updated(blockKey, updatedBlock)

      yard.copy(blocks = updatedBlocks)
    }
  }.getOrElse {
    println(s"\n❌ Could not find stack at $loc — returning original yard.")
    yard
  }

  def printStack(stack: Stack): Unit = {
    if (stack.containers.isEmpty) println("   (Empty stack)")
    else {
      stack.containers.zipWithIndex.foreach { case (c, i) =>
        println(f"   ▪ Tier ${i + 1} → ${c.containerNumber}%-8s | ${c.containerType}%-7s | ${c.containerSize}%-10s | ${c.grossWeight} kg gross")
      }
    }
  }


}
