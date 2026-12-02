package aoc2018.day06

import aoc2018.util.AocError

/** A named coordinate `x, y` — a candidate "safe" location for the Chronal Coordinates device. */
final case class Point(x: Int, y: Int)

/** Manhattan distance between an integer grid point `(x, y)` and a coordinate. */
private[day06] def manhattan(x: Int, y: Int, point: Point): Int = math.abs(x - point.x) +
  math.abs(y - point.y)

/** Parse a list of `x, y` coordinates, preserving line order, and reject a file with none. */
def parse(filename: String, input: String): Either[AocError, Seq[Point]] =
  val points = input.linesIterator.zipWithIndex.toSeq
  if points.isEmpty then Left(AocError.ParseError(filename, "expected at least one coordinate"))
  else
    points.foldLeft[Either[AocError, Seq[Point]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      for
        result <- acc
        point <- parsePoint(filename, line, index + 1)
      yield result :+ point
    }
end parse

private[day06] def parsePoint(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Point] = line.split(",", 2) match
  case Array(xRaw, yRaw) =>
    for
      x <- coordinate(filename, "x", xRaw, lineNumber)
      y <- coordinate(filename, "y", yRaw, lineNumber)
    yield Point(x, y)
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'x, y': $line"))
end parsePoint

private def coordinate(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.trim.toIntOption.filter(_ >= 0).toRight(AocError.ParseError(
  filename,
  s"line $lineNumber: $field must be a non-negative integer: $raw",
))
end coordinate
