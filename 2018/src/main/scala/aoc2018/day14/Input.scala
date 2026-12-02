package aoc2018.day14

import aoc2018.util.AocError

/** The number of recipes already on the scoreboard before reading the ten that follow. */
final case class Input(recipeCount: Int)

/** Parse the puzzle input: a single non-negative integer. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  trimmed.toIntOption.filter(_ >= 0) match
    case Some(count) => Right(Input(count))
    case None => Left(AocError.ParseError(filename, s"expected a non-negative integer: $trimmed"))
  end match
end parse
