package aoc2020.day09

import aoc2020.util.AocError

/** The XMAS data stream read from the input, in transmission order. */
final case class Input(numbers: Seq[XmasNumber])

/** Parse every trimmed line as a non-negative XMAS number; at least one number is required. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex.foldLeft[Either[AocError, Seq[XmasNumber]]](Right(Seq.empty)) {
    case (result, (rawLine, index)) =>
      val lineNumber = index + 1
      val line = rawLine.trim
      for
        numbers <- result
        number <- parseXmasNumber(filename, line, lineNumber)
      yield numbers :+ number
  }.flatMap { numbers =>
    if numbers.isEmpty then Left(AocError.ParseError(filename, "expected at least one XMAS number"))
    else Right(Input(numbers))
  }
end parse

private def parseXmasNumber(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, XmasNumber] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if !line.forall(isAsciiDigit) then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected a non-negative integer, got \"$line\"")
    )
  else
    line.toLongOption.map(xmasNumber).toRight(
      AocError.ParseError(filename, s"line $lineNumber: XMAS number is out of range: \"$line\"")
    )
end parseXmasNumber

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'
