package aoc2025.day05

import aoc2025.util.AocError

/** Parse fresh ranges and available ingredient IDs separated by a blank line. */
def parse(filename: String, input: String): Either[AocError, Database] =
  val lines = input.linesIterator.toSeq
  lines.indexWhere(_.trim.isEmpty) match
    case -1 => Left(
        AocError.ParseError(filename, "expected a blank line separating ranges from available IDs")
      )
    case separatorIndex =>
      val rangeLines = lines.take(separatorIndex).zipWithIndex
        .filter((line, _) => line.trim.nonEmpty)
      val availableLines = lines.drop(separatorIndex + 1).zipWithIndex
        .withFilter((line, _) => line.trim.nonEmpty)
        .map((line, offset) => (line, separatorIndex + offset + 1))
      for
        ranges <- parseRanges(filename, rangeLines)
        available <- parseAvailable(filename, availableLines)
      yield Database(ranges, available)
end parse

/** Parse every non-blank line before the separator as an inclusive fresh range. */
private def parseRanges(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[IngredientRange]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one fresh range"))
  else
    lines.foldLeft[Either[AocError, Seq[IngredientRange]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(ranges => parseRange(filename, index + 1, line).map(ranges :+ _))
    }
end parseRanges

/** Parse every non-blank line after the separator as an available ingredient ID. */
private def parseAvailable(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[Long]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one available ingredient ID"))
  else
    lines.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      acc.flatMap(ids => parseId(filename, index + 1, line.trim).map(ids :+ _))
    }
end parseAvailable

/** Parse one `start-end` range and validate that start does not exceed end. */
private def parseRange(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, IngredientRange] = line.trim.split("-", -1).toSeq match
  case Seq(startText, endText) =>
    for
      start <- parseId(filename, lineNumber, startText)
      end <- parseId(filename, lineNumber, endText)
      range <-
        if start <= end then Right(IngredientRange(start, end))
        else
          Left(
            AocError.ParseError(filename, s"line $lineNumber: range start $start exceeds end $end")
          )
    yield range
  case _ => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected range 'start-end' in '${line.trim}'")
    )
end parseRange

/** Parse a non-negative ingredient ID. */
private def parseId(filename: String, lineNumber: Int, text: String): Either[AocError, Long] = text
  .toLongOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid ingredient ID '$text'"))
