package aoc2022.day02

import aoc2022.util.AocError

/** The guide's encrypted second column (X, Y, Z). Part 1 reads it as the shape to play; part 2
  * reads it as the outcome the round must end in.
  */
enum Strategy:
  case X
  case Y
  case Z
end Strategy

/** Translate the guide's encrypted second-column symbol (X/Y/Z). */
def parseStrategy(filename: String, lineNumber: Int, token: String): Either[AocError, Strategy] =
  token match
    case "X" => Right(Strategy.X)
    case "Y" => Right(Strategy.Y)
    case "Z" => Right(Strategy.Z)
    case _   =>
      Left(AocError.ParseError(filename, s"line $lineNumber: unknown response symbol: '$token'"))
end parseStrategy
