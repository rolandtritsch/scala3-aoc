package aoc2023.day01

import aoc2023.util.AocError

/** Parse every calibration line into its recognized digits in reading order. */
def parse(filename: String, input: String): Either[AocError, Seq[CalibrationLine]] =
  val lines = input.linesIterator.zipWithIndex
    .foldLeft[Either[AocError, Seq[CalibrationLine]]](Right(Seq.empty)) {
      case (acc, (raw, index)) =>
        if raw.trim.isEmpty then acc
        else
          for
            parsed <- acc
            line <- parseLine(filename, raw, index + 1)
          yield parsed :+ line
    }
  lines.flatMap { parsed =>
    if parsed.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one calibration line"))
    else Right(parsed)
  }
end parse

/** Parse one line into its recognized digit occurrences. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, CalibrationLine] =
  val occurrences = line.indices.flatMap(index => occurrenceAt(line, index))
  if occurrences.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one digit"))
  else Right(CalibrationLine(occurrences))
end parseLine

/** The digit recognized at one character position, preferring a numeral. */
private def occurrenceAt(line: String, index: Int): Option[DigitOccurrence] =
  digitFromChar(line.charAt(index)).map(digit => DigitOccurrence(digit, DigitForm.Numeral))
    .orElse(digitWordAt(line, index).map(digit => DigitOccurrence(digit, DigitForm.Word)))
