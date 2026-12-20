package aoc2020.day05

import aoc2020.util.AocError

final case class Input(passes: Seq[BoardingPass])

/** Parse every trimmed line as a boarding pass; at least one pass is required. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex.foldLeft[Either[AocError, Seq[BoardingPass]]](Right(Seq.empty)) {
    case (result, (rawLine, index)) =>
      val lineNumber = index + 1
      val line = rawLine.trim
      for
        passes <- result
        pass <- parseBoardingPass(filename, line, lineNumber)
      yield passes :+ pass
  }.flatMap { passes =>
    if passes.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one boarding pass"))
    else Right(Input(passes))
  }
end parse
