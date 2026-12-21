package aoc2022.day02

import aoc2022.util.AocError

/** The three hand shapes in Rock Paper Scissors. */
enum Shape:
  case Rock
  case Paper
  case Scissors
end Shape

/** Score awarded for playing the given shape (Rock 1, Paper 2, Scissors 3). */
def shapeScore(shape: Shape): Int = shape match
  case Shape.Rock     => 1
  case Shape.Paper    => 2
  case Shape.Scissors => 3

/** Translate an opponent's encrypted symbol (A/B/C). */
def parseOpponent(filename: String, lineNumber: Int, token: String): Either[AocError, Shape] =
  token match
    case "A" => Right(Shape.Rock)
    case "B" => Right(Shape.Paper)
    case "C" => Right(Shape.Scissors)
    case _   =>
      Left(AocError.ParseError(filename, s"line $lineNumber: unknown opponent symbol: '$token'"))
end parseOpponent

/** Translate the guide's response symbol (X/Y/Z). */
def parseResponse(filename: String, lineNumber: Int, token: String): Either[AocError, Shape] =
  token match
    case "X" => Right(Shape.Rock)
    case "Y" => Right(Shape.Paper)
    case "Z" => Right(Shape.Scissors)
    case _   =>
      Left(AocError.ParseError(filename, s"line $lineNumber: unknown response symbol: '$token'"))
end parseResponse
