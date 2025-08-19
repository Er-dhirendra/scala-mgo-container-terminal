import datapreparations.{ContainerRequestGenerator, YardBuilder}
import model.Yard
import utils.YardOptimization

object TerminalExample extends App {
  val yard: Yard = YardBuilder.createYard()
  val allRequests = ContainerRequestGenerator.generateRequests()
  println(s"Created yard: ${yard.yardName} with ${yard.blocks.size} blocks")
  YardBuilder.printYard(yard)
  val counts = yard.blocks.values
    .flatMap(_.bays.values)
    .flatMap(_.stacks.values)
    .flatMap(_.containers)
    .groupBy(c => (c.containerType, c.containerSize))

  counts.foreach { case ((containerType, containerSize), count) =>
    println(f"$containerType%-10s | $containerSize%-15s | ${count.size}%3d")
  }
  allRequests.foreach{ request =>
    val loc = YardOptimization.runOptimization(yard = yard, restrictions = Nil, request)
    YardBuilder.applyPlacement(yard, request,loc)
    Thread.sleep(100)
  }
}