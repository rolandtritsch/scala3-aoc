package aoc2017.day03

import aoc2017.util.AocError

final case class Input(value: Int)

def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected non-empty integer"))
  else
    scala.util.Try(trimmed.toInt).toEither.left
      .map(e => AocError.ParseError(filename, s"expected integer, got '$trimmed': ${e.getMessage}"))
      .map(Input.apply)

end parse
