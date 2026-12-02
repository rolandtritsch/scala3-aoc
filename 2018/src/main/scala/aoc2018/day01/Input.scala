package aoc2018.day01

import aoc2018.util.AocError

final case class Input(changes: Seq[Change])

/** Parse each line into a signed frequency change; a blank or malformed line is rejected. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Change]]](Right(Seq.empty)) { case (result, (line, index)) =>
    for
      changes <- result
      change <- parseChange(filename, line, index + 1)
    yield change +: changes
  }.map(changes => Input(changes.reverse))
end parse
