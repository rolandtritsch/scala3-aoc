package aoc2017.day17

import aoc2017.util.AocError

/** The number of positions the spinlock advances between insertions. */
final case class Input(stepCount: Int)

def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected a non-negative integer"))
  else
    trimmed.toIntOption match
      case Some(steps) if steps >= 0 => Right(Input(steps))
      case _                         =>
        Left(AocError.ParseError(filename, s"expected a non-negative integer, got '$trimmed'"))

end parse
