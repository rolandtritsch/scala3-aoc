package aoc2022.day12

/** A zero-based grid coordinate. */
final case class Position(row: Int, column: Int)

/** The four orthogonally adjacent positions. */
def neighbors(position: Position): Seq[Position] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
  .map { case (rowDelta, columnDelta) =>
    Position(position.row + rowDelta, position.column + columnDelta)
  }
