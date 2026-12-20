package aoc2020.day15

import aoc2020.util.AocError

final case class Input(startingNumbers: Seq[SpokenNumber])

/** Parse the single comma-separated line of non-negative starting numbers. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one starting number"))
  else
    trimmed.split(",", -1).toSeq.zipWithIndex
      .foldLeft[Either[AocError, Seq[SpokenNumber]]](Right(Seq.empty)) {
        case (result, (rawToken, index)) =>
          val token = rawToken.trim
          for
            numbers <- result
            number <- parseSpokenNumber(filename, token, index + 1)
          yield numbers :+ number
      }.map(numbers => Input(numbers))
end parse

private[day15] def parseSpokenNumber(
    filename: String,
    token: String,
    position: Int,
): Either[AocError, SpokenNumber] = token.toIntOption.filter(_ >= 0).toRight(AocError.ParseError(
  filename,
  s"starting number $position: expected a non-negative integer, got \"$token\"",
)).map(spokenNumber)
end parseSpokenNumber
