package aoc2021.day10

import aoc2021.util.AocError

/** The validated Day10 input: every navigation line. */
final case class Input(lines: Seq[Line])
end Input

/** Parse every line as a non-empty sequence of navigation symbols. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one navigation line"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Line]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          parsedLines <- result
          parsedLine <- parseLine(filename, line, index + 1)
        yield parsedLines :+ parsedLine
    }.map(Input.apply)
end parse

private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Line] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a non-empty navigation line"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, Seq[Symbol]]](Right(Seq.empty)) {
      case (result, (character, column)) =>
        for
          symbols <- result
          symbol <- parseSymbol(character).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${column + 1}: invalid navigation character '$character'",
          ))
        yield symbols :+ symbol
    }.map(Line.apply)
end parseLine
