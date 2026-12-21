package aoc2023.day24

import aoc2023.util.AocError

/** Parse and validate the hailstone trajectories from raw input. */
def parse(filename: String, input: String): Either[AocError, Seq[Hailstone]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one hailstone"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Hailstone]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        for
          hailstones <- acc
          hailstone <- parseHailstone(filename, index + 1, line)
        yield hailstones :+ hailstone
    }
end parse

/** Parse one `px, py, pz @ vx, vy, vz` line into a hailstone. */
private def parseHailstone(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Hailstone] = line.split("@", -1).toList match
  case List(positionText, velocityText) =>
    for
      position <- parseTriple(filename, lineNumber, positionText, "position")
      velocity <- parseTriple(filename, lineNumber, velocityText, "velocity")
    yield Hailstone(
      Position3(position._1, position._2, position._3),
      Velocity3(velocity._1, velocity._2, velocity._3),
    )
  case _ => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected position and velocity separated by '@'")
    )
end parseHailstone

/** Parse three comma-separated integers, allowing spaces around each field. */
private def parseTriple(
    filename: String,
    lineNumber: Int,
    text: String,
    label: String,
): Either[AocError, (Long, Long, Long)] = text.split(",", -1).toList match
  case List(xText, yText, zText) =>
    for
      x <- parseLong(filename, lineNumber, xText)
      y <- parseLong(filename, lineNumber, yText)
      z <- parseLong(filename, lineNumber, zText)
    yield (x, y, z)
  case _ => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected three comma-separated integers for $label, got '$text'",
    ))
end parseTriple

/** Parse one integer field, reporting the offending line on failure. */
private def parseLong(filename: String, lineNumber: Int, text: String): Either[AocError, Long] =
  text.trim.toLongOption
    .toRight(AocError.ParseError(filename, s"line $lineNumber: '$text' is not an integer"))
