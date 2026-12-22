package aoc2024.day04

import aoc2024.util.AocError

/** Validated Day04 word search: a rectangular grid of uppercase letters. */
final case class WordSearch(grid: Seq[Seq[Char]])

/** The letter at `position`, or `None` when the position lies outside the word search. */
def letterAt(search: WordSearch, position: Position): Option[Char] = search.grid.lift(position.row)
  .flatMap(_.lift(position.col))

/** All positions in the word search, in row-major reading order. */
def positions(search: WordSearch): Seq[Position] = search.grid.zipWithIndex
  .flatMap((row, rowIndex) => row.indices.map(colIndex => Position(rowIndex, colIndex)))

/** Parse a rectangular grid of uppercase letters. */
def parse(filename: String, input: String): Either[AocError, WordSearch] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty word search"))
  else
    for
      _ <- validateWidth(filename, lines)
      rows <- parseRows(filename, lines)
    yield WordSearch(rows)
end parse

/** Require every word search row to have the same non-zero width. */
private def validateWidth(filename: String, lines: Seq[String]): Either[AocError, Unit] =
  val width = lines.headOption.map(_.length).getOrElse(0)
  if width == 0 then Left(AocError.ParseError(filename, "line 1: empty word search row"))
  else
    lines.zipWithIndex.find((line, _) => line.length != width) match
      case Some((line, index)) => Left(AocError.ParseError(
          filename,
          s"line ${index + 1}: row width ${line.length} does not match $width",
        ))
      case None => Right(())
end validateWidth

/** Parse every row, preserving the first error encountered. */
private def parseRows(filename: String, lines: Seq[String]): Either[AocError, Seq[Seq[Char]]] =
  lines.zipWithIndex.foldLeft[Either[AocError, Seq[Seq[Char]]]](Right(Seq.empty)) {
    case (acc, (line, row)) => acc.flatMap(rows => parseRow(filename, row, line).map(rows :+ _))
  }

/** Parse one row of letters, reporting the first invalid character. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, Seq[Char]] = line
  .zipWithIndex.foldLeft[Either[AocError, Seq[Char]]](Right(Seq.empty)) { case (acc, (char, col)) =>
    acc.flatMap { letters =>
      if char < 'A' || char > 'Z' then
        Left(
          AocError
            .ParseError(filename, s"line ${row + 1}: invalid letter '$char' at column ${col + 1}")
        )
      else Right(letters :+ char)
    }
  }
end parseRow
