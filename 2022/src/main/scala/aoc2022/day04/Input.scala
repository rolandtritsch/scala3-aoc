package aoc2022.day04

import aoc2022.util.AocError

/** The validated list of paired section assignments, one per input line. */
final case class Input(pairs: Seq[AssignmentPair])
end Input

/** Parse one `a-b,c-d` section assignment pair per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one assignment pair"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[AssignmentPair]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          pairs <- result
          pair <- parsePair(filename, line.trim, index + 1)
        yield pairs :+ pair
    }.map(Input(_))
end parse

private def parsePair(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, AssignmentPair] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected an assignment pair"))
  else
    line.split(",", -1).toSeq match
      case Seq(rawFirst, rawSecond) =>
        for
          first <- parseRange(filename, lineNumber, rawFirst)
          second <- parseRange(filename, lineNumber, rawSecond)
        yield AssignmentPair(first, second)
      case _ => Left(
          AocError
            .ParseError(filename, s"line $lineNumber: expected two comma-separated ranges: '$line'")
        )
end parsePair
