package model


trait ContainerSize

object ContainerSize {
  case object TwentyFoot extends ContainerSize

  case object FortyFoot extends ContainerSize

  case object FortyFiveFoot extends ContainerSize
}

trait ContainerType

object ContainerType {
  case object Import extends ContainerType

  case object Export extends ContainerType

  case object Reefer extends ContainerType

  case object Empty extends ContainerType
}


trait ContainerStatus

object ContainerStatus {
  case object Full extends ContainerStatus

  case object Empty extends ContainerStatus
}

case class Container(
                      containerNumber: String,
                      grossWeight: Double,
                      netWeight: Double,
                      containerType: ContainerType,
                      containerSize: ContainerSize,
                      containerStatus: ContainerStatus,
                      outVesselName: Option[String]
                    )


case class Location(block: Int, bay: Int, stack: Int, tier: Int) {
  override def toString: String = s"Block $block, Bay $bay, Stack $stack, Tier $tier"
}


case class CHE(id: String, speed: Double, capacity: Int) {
  override def toString: String = s"CHE-$id (Speed: $speed m/s, Capacity: $capacity)"
}


case class YardRestriction(
                            block: Int,
                            bay: Int,
                            stack: Int,
                            maxTier: Int
                          )


case class Allocation(
                       block: Int,
                       bay: Int,
                       stack: Int,
                       containerType: ContainerType,
                       containerSize: ContainerSize
                     )
case class Stack(stack:Int, containers: List[Container]) {
  def top: Option[Container] = containers.headOption
  def size: Int = containers.size
}

case class Bay(bay: Int, stacks: Map[String, Stack])
case class Block(block:Int, bays: Map[String, Bay])
case class Yard(yardName: String, blocks: Map[String, Block])
