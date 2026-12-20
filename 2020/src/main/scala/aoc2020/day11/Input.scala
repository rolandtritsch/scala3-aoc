package aoc2020.day11

import aoc2020.util.AocError

/** A validated rectangular seating grid.
  *
  * Rows use `IndexedSeq` for constant-time neighbour lookup during repeated simulation rounds.
  */
final case class Input(rows: IndexedSeq[IndexedSeq[SeatState]])

/** Parse every line as a non-empty row of seats and validate that all rows have equal length. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one seat row"))
  else
    val parsedRows = lines.zipWithIndex
      .foldLeft[Either[AocError, IndexedSeq[IndexedSeq[SeatState]]]](Right(Vector.empty)) {
        case (result, (line, index)) =>
          for
            rows <- result
            row <- parseRow(filename, line, index + 1)
          yield rows :+ row
      }
    parsedRows.flatMap(rows => validateRows(filename, rows))
end parse

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, IndexedSeq[SeatState]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty seat row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[SeatState]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          seats <- result
          seat <- parseSeatState(symbol).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${index + 1}: unexpected seat character '$symbol'",
          ))
        yield seats :+ seat
    }
end parseRow

private def validateRows(
    filename: String,
    rows: IndexedSeq[IndexedSeq[SeatState]],
): Either[AocError, Input] = rows.headOption match
  case None           => Left(AocError.ParseError(filename, "expected at least one seat row"))
  case Some(firstRow) =>
    if rows.exists(_.length != firstRow.length) then
      Left(AocError.ParseError(filename, "all seat rows must have the same length"))
    else Right(Input(rows))
end validateRows
