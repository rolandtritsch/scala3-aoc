package aoc2024.day12

/** A zero-based row and column in the garden map. */
final case class Position(row: Int, col: Int)

/** The up, down, left, and right grid neighbors of a position. */
def neighbors(position: Position): Seq[Position] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
  .map((rowDelta, colDelta) => Position(position.row + rowDelta, position.col + colDelta))
