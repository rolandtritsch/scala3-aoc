package aoc2018.day11

/** A fuel-cell grid square identified by its top-left coordinate and side length, printed as
  * `x,y,size`.
  */
final case class Square(x: Int, y: Int, size: Int):
  override def toString: String = s"$x,$y,$size"
end Square
