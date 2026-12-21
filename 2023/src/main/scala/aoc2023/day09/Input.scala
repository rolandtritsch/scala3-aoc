package aoc2023.day09

import aoc2023.util.AocError

/** Parse one whitespace-separated history per line, preserving line order. */
def parse(filename: String, input: String): Either[AocError, Seq[History]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one history line"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[History]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        for
          histories <- acc
          history <- parseHistory(filename, line, index + 1)
        yield histories :+ history
    }
end parse

/** Parse the integer values of one report line, rejecting blank or non-numeric lines. */
private def parseHistory(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, History] =
  val tokens = line.trim.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one value"))
  else
    tokens.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) { (acc, token) =>
      for
        values <- acc
        value <- token.toLongOption
          .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
      yield values :+ value
    }.map(History(_))
end parseHistory
