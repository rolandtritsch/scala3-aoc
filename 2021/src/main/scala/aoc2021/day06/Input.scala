package aoc2021.day06

import aoc2021.util.AocError

/** The validated lanternfish school for one day's input. */
final case class Input(school: School)
end Input

/** Parse the comma-separated list of initial lanternfish timers. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val content = input.trim
  if content.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one lanternfish timer"))
  else
    content.split(",", -1).toSeq.zipWithIndex
      .foldLeft[Either[AocError, Seq[Timer]]](Right(Seq.empty)) { case (result, (token, index)) =>
        for
          timers <- result
          timer <- parseTimer(token.trim).toRight(AocError.ParseError(
            filename,
            s"timer ${index + 1}: expected a value from 0 to ${timerCount - 1}, found '$token'",
          ))
        yield timers :+ timer
      }.map(timers => Input(schoolFromTimers(timers)))
end parse
