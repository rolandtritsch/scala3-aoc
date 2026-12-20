package aoc2020.day17

import aoc2020.util.AocError

/** The cells active in the initial flat slice; all other cells start inactive. */
final case class Input(initial: Set[Cell])

/** Parse rows of '#' (active) and '.' (inactive) into the initial two-dimensional slice. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val rows = input.linesIterator.zipWithIndex.map((rawLine, index) => (rawLine.trim, index + 1))
    .toSeq
  rows.headOption match
    case None => Left(AocError.ParseError(filename, "expected at least one row"))
    case Some((firstRow, _)) if firstRow.isEmpty =>
      Left(AocError.ParseError(filename, "line 1: row is empty"))
    case Some((firstRow, _)) => parseRows(filename, rows, firstRow.length).map(Input(_))
end parse

private def parseRows(
    filename: String,
    rows: Seq[(String, Int)],
    width: Int,
): Either[AocError, Set[Cell]] = rows
  .foldLeft[Either[AocError, Set[Cell]]](Right(Set.empty)) { case (result, (row, lineNumber)) =>
    for
      cells <- result
      _ <- validateRow(filename, row, lineNumber, width)
    yield cells ++ activeCells(row, lineNumber)
  }
end parseRows

private def validateRow(
    filename: String,
    row: String,
    lineNumber: Int,
    width: Int,
): Either[AocError, Unit] =
  if row.length != width then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected row width $width, got ${row.length}")
    )
  else
    row.zipWithIndex.collectFirst {
      case (symbol, column) if !isCellSymbol(symbol) => (symbol, column)
    } match
      case Some((symbol, column)) => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: character ${column + 1}: expected '#' or '.', got '$symbol'",
        ))
      case None => Right(())
end validateRow

private def isCellSymbol(symbol: Char): Boolean = symbol == '#' || symbol == '.'

private def activeCells(row: String, rowNumber: Int): Set[Cell] = row.zipWithIndex
  .collect { case ('#', column) => Cell(column, rowNumber - 1) }.toSet
