package aoc2019.day04

import aoc2019.util.AocError

/** A password range from low to high (inclusive). */
final case class PasswordRange(low: Int, high: Int)

/** Parse the input range line. */
def parse(filename: String, input: String): Either[AocError, PasswordRange] =
  val trimmed = input.trim
  trimmed.split("-") match
    case Array(lowStr, highStr) =>
      for
        low <- lowStr.toIntOption
          .toRight(AocError.ParseError(filename, s"invalid low value: $lowStr"))
        high <- highStr.toIntOption
          .toRight(AocError.ParseError(filename, s"invalid high value: $highStr"))
      yield PasswordRange(low, high)
    case _ => Left(AocError.ParseError(filename, s"expected low-high, got: $trimmed"))
end parse
