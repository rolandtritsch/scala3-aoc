package aoc2018.day10

import aoc2018.util.AocError

/** A point of light with an initial `position` and a `velocity` added to it each second. */
final case class Star(position: Coord, velocity: Coord)

private val LinePattern =
  """position=<\s*(-?\d+),\s*(-?\d+)>\s*velocity=<\s*(-?\d+),\s*(-?\d+)>""".r

/** Parse the `position=<x, y> velocity=<dx, dy>` lines into stars, preserving line order. */
def parse(filename: String, input: String): Either[AocError, Seq[Star]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one star"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Star]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        for
          stars <- acc
          star <- parseStar(filename, line, index + 1)
        yield stars :+ star
    }
end parse

private def parseStar(filename: String, line: String, lineNumber: Int): Either[AocError, Star] =
  line.trim match
    case LinePattern(x, y, dx, dy) =>
      for
        px <- signedInt(filename, "x", x, lineNumber)
        py <- signedInt(filename, "y", y, lineNumber)
        vx <- signedInt(filename, "velocity x", dx, lineNumber)
        vy <- signedInt(filename, "velocity y", dy, lineNumber)
      yield Star(Coord(px, py), Coord(vx, vy))
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected 'position=<x, y> velocity=<dx, dy>': $line",
      ))
end parseStar

private def signedInt(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: $field must be an integer: $raw"))
end signedInt
