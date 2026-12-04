package aoc2018.day23

import aoc2018.util.AocError

/** A nanobot at integer coordinates `x`, `y`, `z` with a Manhattan signal radius `r`. */
final case class Nanobot(x: Int, y: Int, z: Int, r: Int)

private val LinePattern = """pos=<(-?\d+),(-?\d+),(-?\d+)>,\s*r=(\d+)""".r

/** The Manhattan distance between two nanobots. */
def manhattanDistance(a: Nanobot, b: Nanobot): Int = math.abs(a.x - b.x) + math.abs(a.y - b.y) +
  math.abs(a.z - b.z)

/** Parse `pos=<x,y,z>, r=R` lines into nanobots, preserving line order. */
def parse(filename: String, input: String): Either[AocError, Seq[Nanobot]] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one nanobot"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Nanobot]]](Right(Vector.empty)) {
      case (acc, (line, index)) =>
        for
          bots <- acc
          bot <- parseNanobot(filename, line, index + 1)
        yield bots :+ bot
    }
end parse

private def parseNanobot(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Nanobot] = line match
  case LinePattern(xRaw, yRaw, zRaw, rRaw) =>
    for
      x <- signedInt(filename, "x", xRaw, lineNumber)
      y <- signedInt(filename, "y", yRaw, lineNumber)
      z <- signedInt(filename, "z", zRaw, lineNumber)
      r <- nonNegativeInt(filename, "radius", rRaw, lineNumber)
    yield Nanobot(x, y, z, r)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'pos=<x,y,z>, r=R': $line"))
end parseNanobot

private def signedInt(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: $field must be an integer: $raw"))
end signedInt

private def nonNegativeInt(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption.filter(_ >= 0).toRight(
  AocError.ParseError(filename, s"line $lineNumber: $field must be a non-negative integer: $raw")
)
end nonNegativeInt
