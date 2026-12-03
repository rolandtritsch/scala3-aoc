package aoc2018.day11

/** A fuel-cell grid coordinate, printed as `x,y` with the top-left cell at `1,1`. */
final case class Coordinate(x: Int, y: Int):
  override def toString: String = s"$x,$y"
end Coordinate
