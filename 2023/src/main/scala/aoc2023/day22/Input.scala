package aoc2023.day22

import aoc2023.util.AocError

/** Parse and validate the brick snapshot from raw input. */
def parse(filename: String, input: String): Either[AocError, Seq[Brick]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one brick"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Brick]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        for
          bricks <- acc
          brick <- parseBrick(filename, index + 1, line)
        yield bricks :+ brick
    }
end parse

/** Parse one `x1,y1,z1~x2,y2,z2` line into a validated brick. */
private def parseBrick(filename: String, lineNumber: Int, line: String): Either[AocError, Brick] =
  line.split("~", -1).toList match
    case List(startText, endText) =>
      for
        start <- parseCoordinate(filename, lineNumber, startText)
        end <- parseCoordinate(filename, lineNumber, endText)
        brick = brickBetween(start, end)
        _ <- validateBrick(filename, lineNumber, brick)
      yield brick
    case _ => Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected two coordinates separated by '~'")
      )
end parseBrick

/** Parse one `x,y,z` coordinate triple. */
private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Coordinate] = text.split(",", -1).toList match
  case List(xText, yText, zText) =>
    for
      x <- parseInt(filename, lineNumber, xText)
      y <- parseInt(filename, lineNumber, yText)
      z <- parseInt(filename, lineNumber, zText)
    yield Coordinate(x, y, z)
  case _ => Left(
      AocError.ParseError(filename, s"line $lineNumber: expected an x,y,z coordinate, got '$text'")
    )
end parseCoordinate

/** Parse one integer field, reporting the offending line on failure. */
private def parseInt(filename: String, lineNumber: Int, text: String): Either[AocError, Int] = text
  .toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: '$text' is not an integer"))

/** Reject bricks that are not straight lines or that start below the ground. */
private def validateBrick(filename: String, lineNumber: Int, brick: Brick): Either[AocError, Unit] =
  if !isStraightLine(brick) then
    Left(AocError.ParseError(filename, s"line $lineNumber: brick is not a straight line of cubes"))
  else if brick.zMin < 1 then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: brick starts below ground at z=${brick.zMin}")
    )
  else Right(())
end validateBrick
