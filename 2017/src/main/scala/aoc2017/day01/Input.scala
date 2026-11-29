package aoc2017.day01

import aoc2017.util.AocError

opaque type Digit = Int

object Digit:

  def apply(value: Int): Either[AocError, Digit] =
    if value >= 0 && value <= 9 then Right(value)
    else Left(AocError.ParseError("digit", s"expected digit 0-9, got $value"))

  extension (d: Digit) def value: Int = d

final case class Input(digits: Seq[Digit])

def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected non-empty digit sequence"))
  else
    trimmed.map(_.asDigit).foldLeft[Either[AocError, Seq[Digit]]](Right(Seq.empty)) {
      (acc, charDigit) =>
        for
          seq <- acc
          digit <- Digit(charDigit)
        yield seq :+ digit
    }.map(Input.apply)

end parse
