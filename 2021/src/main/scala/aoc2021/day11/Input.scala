package aoc2021.day11

import aoc2021.util.AocError

/** A validated Day11 input: a rectangular grid of octopus energy levels. */
final case class Input(grid: IndexedSeq[IndexedSeq[Energy]])
end Input

/** Parse every non-empty line as a row of single-digit energy levels and verify equal row lengths.
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one octopus row"))
  else
    lines.zipWithIndex
      .foldLeft[Either[AocError, IndexedSeq[IndexedSeq[Energy]]]](Right(Vector.empty)) {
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
): Either[AocError, IndexedSeq[Energy]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty octopus row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[Energy]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          levels <- result
          level <- parseEnergy(symbol).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${index + 1}: unexpected energy digit '$symbol'",
          ))
        yield levels :+ level
    }
end parseRow

private def validateRows(
    filename: String,
    rows: IndexedSeq[IndexedSeq[Energy]],
): Either[AocError, Input] = rows.headOption match
  case None           => Left(AocError.ParseError(filename, "expected at least one octopus row"))
  case Some(firstRow) =>
    if rows.exists(_.length != firstRow.length) then
      Left(AocError.ParseError(filename, "all octopus rows must have the same length"))
    else Right(Input(rows))
end validateRows
