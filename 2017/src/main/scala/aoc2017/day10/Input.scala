package aoc2017.day10

import aoc2017.util.AocError

opaque type Length = Int

object Length:

  def apply(value: Int): Either[AocError, Length] =
    if value >= 0 && value <= 255 then Right(value)
    else Left(AocError.ParseError("length", s"expected length 0-255, got $value"))

  extension (l: Length) def value: Int = l

final case class Input(lengths: Seq[Length])

def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected non-empty length sequence"))
  else
    trimmed.split(",").toSeq.foldLeft[Either[AocError, Seq[Length]]](Right(Seq.empty)) {
      (acc, part) =>
        for
          seq <- acc
          num <- part.trim.toIntOption
            .toRight(AocError.ParseError(filename, s"expected integer, got '$part'"))
          length <- Length(num)
        yield seq :+ length
    }.map(Input.apply)

end parse
