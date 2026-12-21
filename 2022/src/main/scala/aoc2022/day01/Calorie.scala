package aoc2022.day01

import aoc2022.util.AocError

/** One food item's calorie count. */
opaque type Calorie = Int

/** Underlying calorie count of a validated item. */
def calorieCount(calorie: Calorie): Int = calorie

/** Parse one non-negative calorie count. */
def parseCalorie(filename: String, lineNumber: Int, token: String): Either[AocError, Calorie] =
  token.toIntOption match
    case Some(value) if value >= 0 => Right(value)
    case _                         => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected a non-negative calorie count: '$token'",
      ))
end parseCalorie
