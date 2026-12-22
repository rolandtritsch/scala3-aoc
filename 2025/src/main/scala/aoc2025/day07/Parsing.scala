package aoc2025.day07

import aoc2025.util.AocError

/** Parse the manifold diagram, validating its rectangular shape and single start cell. */
def parse(filename: String, input: String): Either[AocError, Manifold] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one manifold row"))
  else
    val width = lines.headOption.map(_.length).getOrElse(0)
    for
      rows <- parseRows(filename, lines, width)
      startColumn <- validateStart(filename, rows)
      _ <- validateSplitters(filename, rows)
    yield Manifold(rows, startColumn)
end parse

/** Parse every row into cells, rejecting any line whose width differs from the first row. */
private def parseRows(
    filename: String,
    lines: Seq[String],
    width: Int,
): Either[AocError, Seq[Seq[Cell]]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Seq[Seq[Cell]]]](Right(Seq.empty)) { case (acc, (line, index)) =>
    acc.flatMap(rows => parseRow(filename, index + 1, line, width).map(rows :+ _))
  }
end parseRows

/** Parse one manifold row of the expected width. */
private def parseRow(
    filename: String,
    lineNumber: Int,
    line: String,
    width: Int,
): Either[AocError, Seq[Cell]] =
  if width == 0 then Left(AocError.ParseError(filename, s"line $lineNumber: empty manifold row"))
  else if line.length != width then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected $width columns, got ${line.length}")
    )
  else
    line.zipWithIndex.foldLeft[Either[AocError, Seq[Cell]]](Right(Seq.empty)) {
      case (acc, (character, column)) => acc
          .flatMap(cells => parseCell(filename, lineNumber, column, character).map(cells :+ _))
    }
end parseRow

/** Translate one input symbol into its manifold cell. */
private def parseCell(
    filename: String,
    lineNumber: Int,
    column: Int,
    character: Char,
): Either[AocError, Cell] = character match
  case '.'   => Right(Cell.Empty)
  case '^'   => Right(Cell.Splitter)
  case 'S'   => Right(Cell.Start)
  case other => Left(AocError.ParseError(
      filename,
      s"line $lineNumber, column ${column + 1}: invalid manifold character '$other'",
    ))
end parseCell

/** Require exactly one start cell, on the first row, and return its column. */
private def validateStart(filename: String, rows: Seq[Seq[Cell]]): Either[AocError, Int] =
  val starts = rows.zipWithIndex.flatMap { (row, rowIndex) =>
    row.zipWithIndex.collect { case (Cell.Start, column) => (rowIndex, column) }
  }
  starts match
    case Seq()            => Left(AocError.ParseError(filename, "expected one start S, found none"))
    case Seq((0, column)) => Right(column)
    case Seq((rowIndex, _)) =>
      Left(AocError.ParseError(filename, s"line ${rowIndex + 1}: start S must be on the first row"))
    case _ => Left(AocError.ParseError(filename, s"expected one start S, found ${starts.length}"))
end validateStart

/** Require every splitter to have cells immediately to its left and right. */
private def validateSplitters(filename: String, rows: Seq[Seq[Cell]]): Either[AocError, Unit] =
  rows.zipWithIndex.flatMap { (row, rowIndex) =>
    row.zipWithIndex.collect {
      case (Cell.Splitter, column) if column == 0 || column == row.length - 1 => (rowIndex, column)
    }
  }.headOption match
    case Some((rowIndex, column)) => Left(AocError.ParseError(
        filename,
        s"line ${rowIndex + 1}, column ${column + 1}: splitter needs cells on both sides",
      ))
    case None => Right(())
end validateSplitters
