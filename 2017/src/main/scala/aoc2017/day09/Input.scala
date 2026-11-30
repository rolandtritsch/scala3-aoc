package aoc2017.day09

import aoc2017.util.AocError

opaque type StreamChar = Char

object StreamChar:

  def apply(value: Char): Either[AocError, StreamChar] = Right(value)

  extension (c: StreamChar) def value: Char = c

final case class Input(chars: Seq[StreamChar])

def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected non-empty stream"))
  else
    trimmed.foldLeft[Either[AocError, Seq[StreamChar]]](Right(Seq.empty)) { (acc, char) =>
      for
        seq <- acc
        sc <- StreamChar(char)
      yield seq :+ sc
    }.map(Input.apply)

end parse
