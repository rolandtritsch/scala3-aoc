package aoc2022.day20

import aoc2022.util.AocError

/** The validated encrypted coordinate file. */
final case class Input(values: Seq[Long])
end Input

/** Parse one integer per line, requiring a mixable file with a single zero. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one number"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          values <- result
          value <- parseLine(filename, line.trim, index + 1)
        yield values :+ value
    }.flatMap(values => validate(filename, values))
end parse

private def validate(filename: String, values: Seq[Long]): Either[AocError, Input] =
  if values.size < 2 then
    Left(AocError.ParseError(filename, "expected at least two numbers to mix"))
  else if values.count(_ == 0L) != 1 then
    Left(AocError.ParseError(filename, "expected exactly one zero value"))
  else Right(Input(values))
end validate

private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Long] =
  line.toLongOption
    .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid number: '$line'"))
