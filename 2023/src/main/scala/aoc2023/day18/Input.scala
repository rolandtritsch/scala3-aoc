package aoc2023.day18

import aoc2023.util.AocError

/** Parse and validate the dig plan from raw input. */
def parse(filename: String, input: String): Either[AocError, Seq[Step]] =
  val numbered = input.linesIterator.zipWithIndex.map((line, index) => (line, index + 1)).toSeq
  if numbered.isEmpty then Left(AocError.ParseError(filename, "expected a dig plan"))
  else
    numbered.foldLeft[Either[AocError, Vector[Step]]](Right(Vector.empty)) {
      case (acc, (line, lineNumber)) =>
        for
          steps <- acc
          step <- parseLine(filename, lineNumber, line)
        yield steps :+ step
    }
end parse

/** Parse one "<direction> <distance> (<colour>)" line. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Step] =
  line.trim.split(" ", -1).toSeq match
    case Seq(directionToken, distanceToken, colourToken) =>
      for
        direction <- parseDirection(filename, lineNumber, directionToken)
        distance <- parseDistance(filename, lineNumber, distanceToken)
        color <- parseColour(filename, lineNumber, colourToken)
        encoded <- Color.decode(color).toRight(
          AocError.ParseError(filename, s"line $lineNumber: colour '$colourToken' encodes no dig")
        )
      yield Step(direction, distance, color, encoded)
    case _ => Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected '<direction> <distance> (<colour>)'")
      )
end parseLine

/** Translate a one-letter heading into its direction. */
private def parseDirection(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Direction] = token match
  case "U" => Right(Direction.Up)
  case "D" => Right(Direction.Down)
  case "L" => Right(Direction.Left)
  case "R" => Right(Direction.Right)
  case _   => Left(AocError.ParseError(filename, s"line $lineNumber: unknown direction '$token'"))
end parseDirection

/** Parse a positive distance in metres. */
private def parseDistance(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Long] = token.toLongOption.filter(_ > 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid distance '$token'"))
end parseDistance

/** Parse the parenthesised colour token, keeping the '#' that the validator expects. */
private def parseColour(filename: String, lineNumber: Int, token: String): Either[AocError, Color] =
  val colour = token match
    case s"($hex)" => Color.parse(hex)
    case _         => None
  colour.toRight(AocError.ParseError(filename, s"line $lineNumber: invalid colour '$token'"))
