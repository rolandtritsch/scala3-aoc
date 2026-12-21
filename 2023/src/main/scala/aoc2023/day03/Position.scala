package aoc2023.day03

/** A zero-based cell coordinate in an engine schematic. */
case class Position(row: Int, col: Int)

/** Orthogonally and diagonally adjacent positions; callers intersect with actual grid values. */
def adjacent(position: Position): Seq[Position] =
  for
    dr <- Seq(-1, 0, 1)
    dc <- Seq(-1, 0, 1) if dr != 0 || dc != 0
  yield Position(position.row + dr, position.col + dc)
