package aoc2024.day15

import scala.annotation.tailrec

/** Sum the GPS coordinates of every wide box after the robot attempts every move. */
def part2(puzzle: WarehousePuzzle): Int =
  val wide = widen(puzzle.warehouse)
  val finished = puzzle.moves.foldLeft(wide)(moveWideRobot)
  finished.boxes.toSeq.map(gps).sum

/** Apply one attempted robot move in a wide warehouse, pushing boxes that all fit. */
private def moveWideRobot(warehouse: WideWarehouse, direction: Direction): WideWarehouse =
  val next = advance(warehouse.robot, direction)
  if isWideWall(warehouse, next) then warehouse
  else
    boxAt(warehouse, next) match
      case None      => warehouse.copy(robot = next)
      case Some(box) => collectStack(warehouse, Set(box), Set.empty, direction) match
          case None        => warehouse
          case Some(stack) => shiftBoxes(warehouse, stack, direction).copy(robot = next)
end moveWideRobot

/** Whether `position` is outside the map or marked `#`. */
private def isWideWall(warehouse: WideWarehouse, position: Position): Boolean = position.row < 0 ||
  position.row >= warehouse.height || position.col < 0 || position.col >= warehouse.width ||
  warehouse.walls.contains(position)

/** The two cells a wide box whose left cell is `box` spans. */
private def boxCells(box: Position): Seq[Position] = Seq(box, Position(box.row, box.col + 1))

/** The left cell of the wide box covering `position`, or `None` when that cell is empty. */
private def boxAt(warehouse: WideWarehouse, position: Position): Option[Position] =
  if warehouse.boxes.contains(position) then Some(position)
  else
    val left = Position(position.row, position.col - 1)
    Option.when(warehouse.boxes.contains(left))(left)

/** Collect every box a push moves, or `None` when any box would move into a wall. */
@tailrec
private def collectStack(
    warehouse: WideWarehouse,
    pending: Set[Position],
    collected: Set[Position],
    direction: Direction,
): Option[Set[Position]] = pending.headOption match
  case None      => Some(collected)
  case Some(box) =>
    val destinations = boxCells(box).map(advance(_, direction))
    if destinations.exists(isWideWall(warehouse, _)) then None
    else
      val moved = collected + box
      val more = destinations.flatMap(boxAt(warehouse, _)).filterNot(moved.contains)
      collectStack(warehouse, pending - box ++ more, moved, direction)
end collectStack

/** Move every box in `stack` one cell in `direction`. */
private def shiftBoxes(
    warehouse: WideWarehouse,
    stack: Set[Position],
    direction: Direction,
): WideWarehouse = warehouse
  .copy(boxes = warehouse.boxes -- stack ++ stack.map(advance(_, direction)))
end shiftBoxes
