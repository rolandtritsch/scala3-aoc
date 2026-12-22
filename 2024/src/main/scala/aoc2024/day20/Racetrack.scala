package aoc2024.day20

import aoc2024.util.AocError

/** Validated Day20 racetrack: the grid plus its unique start and end positions. */
final case class Racetrack(cells: Seq[Seq[Cell]], start: Position, end: Position)

/** Minimum time saving, in picoseconds, that a counted cheat must achieve. */
val minimumSaving = 100

/** Whether `position` lies inside the grid on a track cell. */
def isTrack(racetrack: Racetrack, position: Position): Boolean = racetrack.cells.lift(position.row)
  .flatMap(_.lift(position.col)).contains(Cell.Track)

/** Parse the map, requiring a non-empty rectangle with one start, one end, and a track path. */
def parse(filename: String, input: String): Either[AocError, Racetrack] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      _ <- validateWidth(filename, lines)
      rows <- parseCells(filename, lines)
      endpoints <- uniqueEndpoints(filename, rows)
      (start, end) = endpoints
      racetrack = Racetrack(rows.map(_.cells), start, end)
      _ <- validateConnected(filename, racetrack)
    yield racetrack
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

/** Translate every map character into a cell, collecting all start and end markers. */
private def parseCells(filename: String, lines: Seq[String]): Either[AocError, Seq[ParsedRow]] =
  lines.zipWithIndex.foldLeft[Either[AocError, Seq[ParsedRow]]](Right(Seq.empty)) {
    case (acc, (line, row)) => acc.flatMap(rows => parseRow(filename, row, line).map(rows :+ _))
  }

/** Require exactly one start and one end marker across all parsed rows. */
private def uniqueEndpoints(
    filename: String,
    rows: Seq[ParsedRow],
): Either[AocError, (Position, Position)] =
  val starts = rows.flatMap(_.starts)
  val ends = rows.flatMap(_.ends)
  (starts, ends) match
    case (Seq(start), Seq(end)) => Right((start, end))
    case (Seq(), _)             => Left(AocError.ParseError(filename, "expected a start 'S'"))
    case (_, Seq())             => Left(AocError.ParseError(filename, "expected an end 'E'"))
    case _ => Left(AocError.ParseError(filename, "expected exactly one start 'S' and one end 'E'"))
end uniqueEndpoints

/** Translate one row, reporting the first invalid character with its line and column. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, ParsedRow] = line
  .zipWithIndex
  .foldLeft[Either[AocError, ParsedRow]](Right(ParsedRow(Seq.empty, Seq.empty, Seq.empty))) {
    case (acc, (char, col)) => acc.flatMap(parsed => appendCell(filename, row, col, char, parsed))
  }

/** Add one map character to a row parse, or report it as invalid. */
private def appendCell(
    filename: String,
    row: Int,
    col: Int,
    char: Char,
    parsed: ParsedRow,
): Either[AocError, ParsedRow] = cellOf(char) match
  case Some(cell) =>
    val position = Position(row, col)
    Right(ParsedRow(
      parsed.cells :+ cell,
      if char == 'S' then parsed.starts :+ position else parsed.starts,
      if char == 'E' then parsed.ends :+ position else parsed.ends,
    ))
  case None => Left(AocError.ParseError(
      filename,
      s"line ${row + 1}: invalid map character '$char' at column ${col + 1}",
    ))
end appendCell

/** Map one map character to a cell, or `None` when the character is not part of the map. */
private def cellOf(char: Char): Option[Cell] = PartialFunction.condOpt(char) {
  case '#'             => Cell.Wall
  case '.' | 'S' | 'E' => Cell.Track
}

/** Require the end position to be reachable from the start along track cells. */
private def validateConnected(filename: String, racetrack: Racetrack): Either[AocError, Unit] =
  if trackDistances(racetrack, racetrack.start).contains(racetrack.end) then Right(())
  else Left(AocError.ValidationError(s"$filename: expected a track path from start to end"))
