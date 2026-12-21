package aoc2023.day14

import aoc2023.util.AocError

/** Parse and validate the platform layout from raw input. */
def parse(filename: String, input: String): Either[AocError, Platform] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    rows <- parseRows(filename, grid)
  yield Platform(rows)
end parse

/** Reject empty and ragged layouts. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a platform layout"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "platform rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every platform row must have the same length"))
      else Right(lines)
end validateShape

/** Translate every character of every row into its cell. */
private def parseRows(filename: String, grid: Seq[String]): Either[AocError, Seq[Seq[Cell]]] = grid
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Seq[Cell]]]](Right(Vector.empty)) { case (result, (line, row)) =>
    for
      acc <- result
      cells <- parseRow(filename, row, line)
    yield acc :+ cells
  }
end parseRows

/** Translate one row's characters into cells. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, Seq[Cell]] = line
  .zipWithIndex
  .foldLeft[Either[AocError, Vector[Cell]]](Right(Vector.empty)) { case (result, (char, column)) =>
    for
      acc <- result
      cell <- parseCell(filename, row, column, char)
    yield acc :+ cell
  }
end parseRow

/** Translate one layout character into a cell. */
private def parseCell(filename: String, row: Int, column: Int, char: Char): Either[AocError, Cell] =
  char match
    case '.' => Right(Cell.Empty)
    case 'O' => Right(Cell.Rounded)
    case '#' => Right(Cell.Cube)
    case _   => Left(
        AocError
          .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
      )
end parseCell
