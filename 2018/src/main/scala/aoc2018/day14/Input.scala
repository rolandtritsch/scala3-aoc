package aoc2018.day14

import aoc2018.util.AocError

/** The parsed puzzle input: the number of recipes that part 1 skips before reading the next ten,
  * and the score sequence whose first appearance part 2 locates.
  */
final case class Input(recipeCount: Int, target: Seq[Int])

/** Parse the puzzle input: a single non-empty sequence of decimal digits. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.nonEmpty && trimmed.forall(_.isDigit) then
    trimmed.toIntOption match
      case Some(count) => Right(Input(count, trimmed.map(_.asDigit).toVector))
      case None => Left(AocError.ParseError(filename, s"recipe count is out of range: $trimmed"))
    end match
  else Left(AocError.ParseError(filename, s"expected a non-empty sequence of digits: $trimmed"))
  end if
end parse
