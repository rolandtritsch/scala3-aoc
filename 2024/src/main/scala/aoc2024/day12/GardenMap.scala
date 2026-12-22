package aoc2024.day12

import aoc2024.util.AocError

/** Validated Day12 garden map: a rectangular grid of single-letter plant types. */
final case class GardenMap(plots: Seq[Seq[Char]])

/** Plant type at `position`, or `None` when the position lies outside the map. */
def plantAt(map: GardenMap, position: Position): Option[Char] = map.plots.lift(position.row)
  .flatMap(_.lift(position.col))

/** All positions in the map, in row-major reading order. */
def positions(map: GardenMap): Seq[Position] = map.plots.zipWithIndex
  .flatMap((row, rowIndex) => row.indices.map(colIndex => Position(rowIndex, colIndex)))

/** Parse a rectangular grid of single-letter plant types. */
def parse(filename: String, input: String): Either[AocError, GardenMap] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      _ <- validateWidth(filename, lines)
      plots <- parseRows(filename, lines)
    yield GardenMap(plots)
end parse

/** Require every map row to have the same non-zero width. */
private def validateWidth(filename: String, lines: Seq[String]): Either[AocError, Unit] =
  val width = lines.headOption.map(_.length).getOrElse(0)
  if width == 0 then Left(AocError.ParseError(filename, "line 1: empty map row"))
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

/** Parse one row of plant types, reporting the first invalid character. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, Seq[Char]] = line
  .zipWithIndex.foldLeft[Either[AocError, Seq[Char]]](Right(Seq.empty)) { case (acc, (char, col)) =>
    acc.flatMap { plants =>
      if !char.isLetter then
        Left(
          AocError
            .ParseError(filename, s"line ${row + 1}: invalid plant '$char' at column ${col + 1}")
        )
      else Right(plants :+ char)
    }
  }
end parseRow
