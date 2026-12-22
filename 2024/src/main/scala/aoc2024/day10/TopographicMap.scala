package aoc2024.day10

import aoc2024.util.AocError

/** Validated Day10 topographic map: a rectangular grid of heights 0 through 9. */
final case class TopographicMap(heights: Seq[Seq[Int]])

/** Height at `position`, or `None` when the position lies outside the map. */
def heightAt(map: TopographicMap, position: Position): Option[Int] = map.heights.lift(position.row)
  .flatMap(_.lift(position.col))

/** All positions in the map, in row-major reading order. */
def positions(map: TopographicMap): Seq[Position] = map.heights.zipWithIndex
  .flatMap((row, rowIndex) => row.indices.map(colIndex => Position(rowIndex, colIndex)))

/** Parse a rectangular grid whose digits encode heights 0 through 9. */
def parse(filename: String, input: String): Either[AocError, TopographicMap] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      _ <- validateWidth(filename, lines)
      heights <- parseRows(filename, lines)
    yield TopographicMap(heights)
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
private def parseRows(filename: String, lines: Seq[String]): Either[AocError, Seq[Seq[Int]]] = lines
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Seq[Int]]]](Right(Seq.empty)) { case (acc, (line, row)) =>
    acc.flatMap(rows => parseRow(filename, row, line).map(rows :+ _))
  }

/** Parse one row of digits into heights, reporting the first invalid character. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, Seq[Int]] = line
  .zipWithIndex.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { case (acc, (char, col)) =>
    acc.flatMap { heights =>
      if char < '0' || char > '9' then
        Left(
          AocError
            .ParseError(filename, s"line ${row + 1}: invalid height '$char' at column ${col + 1}")
        )
      else Right(heights :+ char.asDigit)
    }
  }
end parseRow
