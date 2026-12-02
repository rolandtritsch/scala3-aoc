package aoc2017.day22

/** A node location in the seemingly-infinite grid, relative to the starting node at `(0, 0)`. */
final case class Position(row: Int, col: Int):
  /** The position one step forward in the given direction. */
  def step(dir: Direction): Position = Position(row + dir.dRow, col + dir.dCol)

end Position
