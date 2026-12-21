package aoc2021.day15

import aoc2021.util.AocError

/** A validated rectangular map of risk levels.
  *
  * Rows use `IndexedSeq` for constant-time neighbour lookup during the shortest-path search.
  */
final case class Input(grid: IndexedSeq[IndexedSeq[RiskLevel]])
end Input

/** Parse every non-empty line as a row of single-digit risk levels and verify equal row lengths. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one cave row"))
  else
    lines.zipWithIndex
      .foldLeft[Either[AocError, IndexedSeq[IndexedSeq[RiskLevel]]]](Right(Vector.empty)) {
        case (result, (line, index)) =>
          for
            rows <- result
            row <- parseRow(filename, line, index + 1)
          yield rows :+ row
      }.flatMap(rows => validateRows(filename, rows))
end parse

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, IndexedSeq[RiskLevel]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty cave row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[RiskLevel]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          levels <- result
          level <- parseRiskLevel(symbol).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${index + 1}: unexpected risk digit '$symbol'",
          ))
        yield levels :+ level
    }
end parseRow

private def validateRows(
    filename: String,
    rows: IndexedSeq[IndexedSeq[RiskLevel]],
): Either[AocError, Input] = rows.headOption match
  case None           => Left(AocError.ParseError(filename, "expected at least one cave row"))
  case Some(firstRow) =>
    if rows.exists(_.length != firstRow.length) then
      Left(AocError.ParseError(filename, "all cave rows must have the same length"))
    else Right(Input(rows))
end validateRows
