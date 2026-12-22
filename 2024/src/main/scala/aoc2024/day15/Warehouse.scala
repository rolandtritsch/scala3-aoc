package aoc2024.day15

import scala.annotation.tailrec

/** Validated warehouse state before the robot starts moving. */
final case class Warehouse(
    width: Int,
    height: Int,
    walls: Set[Position],
    boxes: Set[Position],
    robot: Position,
)

/** Whether `position` is a wall: outside the map or marked `#`. */
def isWall(warehouse: Warehouse, position: Position): Boolean = position.row < 0 ||
  position.row >= warehouse.height || position.col < 0 || position.col >= warehouse.width ||
  warehouse.walls.contains(position)

/** Apply one attempted robot move, pushing a contiguous box chain when it fits. */
def moveRobot(warehouse: Warehouse, direction: Direction): Warehouse =
  val next = advance(warehouse.robot, direction)
  val free = firstFree(warehouse, next, direction)
  if isWall(warehouse, free) then warehouse
  else if warehouse.boxes.contains(next) then
    warehouse.copy(boxes = warehouse.boxes - next + free, robot = next)
  else warehouse.copy(robot = next)
end moveRobot

/** Advance past a contiguous chain of boxes from `position` to the first non-box cell. */
@tailrec
private def firstFree(warehouse: Warehouse, position: Position, direction: Direction): Position =
  if warehouse.boxes.contains(position) then
    firstFree(warehouse, advance(position, direction), direction)
  else position
