package aoc2024.day14

import aoc2024.util.AocError

/** Validated Day14 input: one robot per line, each with a starting position and velocity. */
final case class Robots(values: Seq[Robot])

/** One "p=0,4 v=3,-3" line. */
private val RobotLine = """p=(-?\d+),(-?\d+) v=(-?\d+),(-?\d+)""".r

/** Parse one robot per line, rejecting blanks, malformed lines, and out-of-space positions. */
def parse(filename: String, input: String): Either[AocError, Robots] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one robot"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Robot]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(robots => parseLine(filename, index + 1, line).map(robots :+ _))
    }.map(Robots.apply)
end parse

/** Parse one robot line after trimming surrounding whitespace; blank lines are errors. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Robot] =
  val trimmed = line.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else
    trimmed match
      case RobotLine(px, py, vx, vy) =>
        for
          position <- parsePosition(filename, lineNumber, px, py)
          velocity <- parseVelocity(filename, lineNumber, vx, vy)
        yield Robot(position, velocity)
      case _ => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: expected 'p=<x>,<y> v=<dx>,<dy>', found '$trimmed'",
        ))
end parseLine

/** Parse a starting position and ensure it lies inside the official tile space. */
private def parsePosition(
    filename: String,
    lineNumber: Int,
    xDigits: String,
    yDigits: String,
): Either[AocError, Position] =
  for
    x <- parseInteger(filename, lineNumber, "X", xDigits)
    y <- parseInteger(filename, lineNumber, "Y", yDigits)
    _ <- validatePosition(filename, lineNumber, x, y)
  yield Position(x, y)
end parsePosition

/** Ensure a starting position lies inside the official tile space. */
private def validatePosition(
    filename: String,
    lineNumber: Int,
    x: Long,
    y: Long,
): Either[AocError, Unit] =
  val bounds = s"${DefaultSpace.width}x${DefaultSpace.height}"
  if x >= 0 && x < DefaultSpace.width && y >= 0 && y < DefaultSpace.height then Right(())
  else
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: position ($x, $y) outside the $bounds space")
    )
end validatePosition

/** Parse a velocity vector; components may be negative. */
private def parseVelocity(
    filename: String,
    lineNumber: Int,
    dxDigits: String,
    dyDigits: String,
): Either[AocError, Velocity] =
  for
    dx <- parseInteger(filename, lineNumber, "dX", dxDigits)
    dy <- parseInteger(filename, lineNumber, "dY", dyDigits)
  yield Velocity(dx, dy)
end parseVelocity

/** Parse a signed integer coordinate, rejecting values that do not fit in a `Long`. */
private def parseInteger(
    filename: String,
    lineNumber: Int,
    axis: String,
    digits: String,
): Either[AocError, Long] = digits.toLongOption.toRight(
  AocError.ParseError(filename, s"line $lineNumber: $axis coordinate out of range: $digits")
)
end parseInteger
