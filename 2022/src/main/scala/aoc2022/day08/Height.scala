package aoc2022.day08

import aoc2022.util.AocError

/** One tree's height, validated from 0 (shortest) through 9 (tallest). */
opaque type Height = Int

/** Underlying height value of a validated tree. */
def heightValue(height: Height): Int = height

/** True when the first tree is strictly shorter than the second. */
def shorterThan(first: Height, second: Height): Boolean = first < second

/** Parse one digit character into a validated tree height. */
def parseHeight(filename: String, row: Int, column: Int, char: Char): Either[AocError, Height] =
  if char >= '0' && char <= '9' then Right(char - '0')
  else
    Left(AocError.ParseError(
      filename,
      s"row ${row + 1}, column ${column + 1}: expected a digit height, found '$char'",
    ))
end parseHeight
