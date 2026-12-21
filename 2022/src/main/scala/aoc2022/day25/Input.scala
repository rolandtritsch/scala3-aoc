package aoc2022.day25

import aoc2022.util.AocError

/** The validated fuel requirements: one SNAFU number per input line. */
final case class Input(numbers: Seq[SnafuNumber])
end Input

/** Parse one SNAFU number per line, rejecting blank lines and unknown digits. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one SNAFU number"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[SnafuNumber]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          numbers <- result
          number <- parseNumber(filename, line.trim, index + 1)
        yield numbers :+ number
    }.map(Input(_))
end parse

private def parseNumber(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, SnafuNumber] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: blank line"))
  else
    line.toSeq.zipWithIndex.foldLeft[Either[AocError, Seq[SnafuDigit]]](Right(Seq.empty)) {
      case (result, (symbol, column)) =>
        for
          digits <- result
          digit <- parseSnafuDigit(symbol).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${column + 1}: invalid SNAFU digit '$symbol'",
          ))
        yield digits :+ digit
    }.map(SnafuNumber(_))
end parseNumber
