package aoc2023.day16

/** A zero-based grid coordinate. */
final case class Position(row: Int, column: Int)

/** Move one cell in the given direction. */
def step(position: Position, direction: Direction): Position =
  val (rowDelta, columnDelta) = delta(direction)
  Position(position.row + rowDelta, position.column + columnDelta)
