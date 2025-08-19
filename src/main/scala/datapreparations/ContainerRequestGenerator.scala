package datapreparations

import model._
import scala.util.Random

object ContainerRequestGenerator {

  private val rand = new Random()

  def generateContainers(count: Int, cType: ContainerType): Seq[Container] = {
    (1 to count).map { i =>
      val numberPrefix = cType match {
        case ContainerType.Export => "E"
        case ContainerType.Import => "I"
        case _ => "X"
      }

      Container(
        containerNumber = f"$numberPrefix${i}%04d",
        grossWeight = 2100 + rand.nextInt(200), // between 2100 and 2299
        netWeight = 1900 + rand.nextInt(100),   // between 1900 and 1999
        containerType = cType,
        containerSize = ContainerSize.FortyFoot,
        containerStatus = ContainerStatus.Full,
        outVesselName = None
      )
    }
  }

  def generateRequests(): Seq[Container] = {
    val exports = generateContainers(10, ContainerType.Export)
    val imports = generateContainers(10, ContainerType.Import)
    Random.shuffle(exports ++ imports) // mix them randomly
  }
}

