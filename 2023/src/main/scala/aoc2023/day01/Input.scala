package aoc2023.day01

import aoc2023.util.AocError

/** Parse every calibration line into its first and last decimal digits. */
def parse(filename: String, input: String): Either[AocError, Seq[Calibration]] =
  val calibrations = input.linesIterator.zipWithIndex
    .foldLeft[Either[AocError, Seq[Calibration]]](Right(Seq.empty)) { case (acc, (raw, index)) =>
      if raw.trim.isEmpty then acc
      else
        for
          parsed <- acc
          calibration <- parseLine(filename, raw, index + 1)
        yield parsed :+ calibration
    }
  calibrations.flatMap { parsed =>
    if parsed.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one calibration line"))
    else Right(parsed)
  }
end parse

/** Parse one line into its first and last decimal digits. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Calibration] =
  val digits = line.iterator.flatMap(digitFromChar).toSeq
  for
    first <- digits.headOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: expected at least one digit"))
    last <- digits.lastOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: expected at least one digit"))
  yield Calibration(first, last)
end parseLine
