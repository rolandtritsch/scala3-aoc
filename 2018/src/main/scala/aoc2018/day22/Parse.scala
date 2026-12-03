package aoc2018.day22

import aoc2018.util.AocError

private val DepthPattern = """depth:\s*(\d+)""".r
private val TargetPattern = """target:\s*(\d+),(\d+)""".r

/** Parse a `depth: N` line followed by a `target: X,Y` line into a scan. */
def parse(filename: String, input: String): Either[AocError, Scan] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.length != 2 then
    Left(AocError.ParseError(filename, "expected a 'depth: N' line and a 'target: X,Y' line"))
  else
    for
      depth <- parseDepth(filename, lines(0))
      target <- parseTarget(filename, lines(1))
    yield Scan(depth, target)
end parse

private def parseDepth(filename: String, line: String): Either[AocError, Int] = line match
  case DepthPattern(raw) => nonNegativeInt(filename, "depth", raw, line)
  case _                 => Left(AocError.ParseError(filename, s"expected 'depth: N': $line"))

private def parseTarget(filename: String, line: String): Either[AocError, Coord] = line match
  case TargetPattern(xRaw, yRaw) =>
    for
      x <- nonNegativeInt(filename, "target x", xRaw, line)
      y <- nonNegativeInt(filename, "target y", yRaw, line)
    yield Coord(x, y)
  case _ => Left(AocError.ParseError(filename, s"expected 'target: X,Y': $line"))
end parseTarget

private def nonNegativeInt(
    filename: String,
    field: String,
    raw: String,
    line: String,
): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"$field must be a non-negative integer: $line"))
end nonNegativeInt
