package aoc2020.day03

import aoc2020.util.AocError

/** The toboggan map.
  *
  * Rows use `IndexedSeq` for constant-time terrain lookup while descending a slope.
  */
final case class Input(rows: IndexedSeq[IndexedSeq[Terrain]])

/** Parse every line as a non-empty row of map squares and validate that all rows have equal length.
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one map row"))
  else
    val parsedRows = lines.zipWithIndex
      .foldLeft[Either[AocError, IndexedSeq[IndexedSeq[Terrain]]]](Right(Vector.empty)) {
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
): Either[AocError, IndexedSeq[Terrain]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty map row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[Terrain]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          squares <- result
          square <- parseTerrain(symbol).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${index + 1}: unexpected map character '$symbol'",
          ))
        yield squares :+ square
    }
end parseRow

private def validateRows(
    filename: String,
    rows: IndexedSeq[IndexedSeq[Terrain]],
): Either[AocError, Input] = rows.headOption match
  case None           => Left(AocError.ParseError(filename, "expected at least one map row"))
  case Some(firstRow) =>
    if rows.exists(_.length != firstRow.length) then
      Left(AocError.ParseError(filename, "all map rows must have the same length"))
    else Right(Input(rows))
end validateRows
