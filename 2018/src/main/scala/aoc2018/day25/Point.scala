package aoc2018.day25

/** A four-dimensional fixed point in spacetime. */
final case class Point(x: Int, y: Int, z: Int, w: Int)

/** Manhattan distance between two points in 4D space. */
private[day25] def manhattan(a: Point, b: Point): Int = math.abs(a.x - b.x) + math.abs(a.y - b.y) +
  math.abs(a.z - b.z) + math.abs(a.w - b.w)

/** Parse a single line `x,y,z,w` into a Point. */
private[day25] def parsePoint(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[aoc2018.util.AocError, Point] = line.split(",", 4) match
  case Array(xRaw, yRaw, zRaw, wRaw) =>
    for
      x <- parseCoord(filename, xRaw, lineNumber, "x")
      y <- parseCoord(filename, yRaw, lineNumber, "y")
      z <- parseCoord(filename, zRaw, lineNumber, "z")
      w <- parseCoord(filename, wRaw, lineNumber, "w")
    yield Point(x, y, z, w)
  case _ =>
    Left(aoc2018.util.AocError.ParseError(filename, s"line $lineNumber: expected 'x,y,z,w': $line"))
end parsePoint

private def parseCoord(
    filename: String,
    raw: String,
    lineNumber: Int,
    label: String,
): Either[aoc2018.util.AocError, Int] = raw.trim.toIntOption.toRight(
  aoc2018.util.AocError.ParseError(filename, s"line $lineNumber: $label must be an integer: $raw")
)
end parseCoord
