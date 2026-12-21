package aoc2022.day06

import aoc2022.util.AocError

/** The validated datastream buffer. */
final case class Input(stream: Datastream)
end Input

/** Parse a single non-empty datastream buffer line, rejecting internal whitespace. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected a datastream buffer"))
  else if trimmed.exists(_.isWhitespace) then
    Left(
      AocError.ParseError(filename, "datastream buffer must be a single line without whitespace")
    )
  else Right(Input(datastream(trimmed)))
end parse
