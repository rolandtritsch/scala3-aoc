package aoc2024.day06

import aoc2024.util.AocError

/** Validated Day06 lab map: the grid plus the guard's starting state. */
final case class Lab(cells: Seq[Seq[Cell]], guard: Guard)

/** Whether `position` lies inside the map on an open cell. */
def isOpen(lab: Lab, position: Position): Boolean = cellAt(lab, position).contains(Cell.Open)

/** The cell at `position`, or `None` when the position is outside the map. */
private def cellAt(lab: Lab, position: Position): Option[Cell] = lab.cells.lift(position.row)
  .flatMap(_.lift(position.col))

/** Whether `position` lies within the map bounds. */
def inBounds(lab: Lab, position: Position): Boolean = lab.cells.lift(position.row)
  .exists(_.lift(position.col).isDefined)

/** Parse the map, requiring a non-empty rectangle with exactly one guard marker. */
def parse(filename: String, input: String): Either[AocError, Lab] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      _ <- validateWidth(filename, lines)
      parsed <- parseRows(filename, lines)
      guard <- uniqueGuard(filename, parsed.guards)
    yield Lab(parsed.cells, guard)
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

/** Translate every map line into cells and guard markers. */
private def parseRows(filename: String, lines: Seq[String]): Either[AocError, ParsedGrid] = lines
  .zipWithIndex.foldLeft[Either[AocError, ParsedGrid]](Right(ParsedGrid(Seq.empty, Seq.empty))) {
    case (acc, (line, row)) => acc.flatMap(grid =>
        parseRow(filename, row, line)
          .map(parsed => ParsedGrid(grid.cells :+ parsed.cells, grid.guards ++ parsed.guards))
      )
  }
end parseRows

/** Translate one row, reporting the first invalid character with its line and column. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, ParsedRow] = line
  .zipWithIndex.foldLeft[Either[AocError, ParsedRow]](Right(ParsedRow(Seq.empty, Seq.empty))) {
    case (acc, (char, col)) => acc.flatMap(parsed => appendChar(filename, row, col, char, parsed))
  }

/** Add one map character to a row parse, or report it as invalid. */
private def appendChar(
    filename: String,
    row: Int,
    col: Int,
    char: Char,
    parsed: ParsedRow,
): Either[AocError, ParsedRow] = char match
  case '#'                   => Right(ParsedRow(parsed.cells :+ Cell.Obstacle, parsed.guards))
  case '.'                   => Right(ParsedRow(parsed.cells :+ Cell.Open, parsed.guards))
  case '^' | '>' | 'v' | '<' =>
    val guard = Guard(Position(row, col), directionOf(char))
    Right(ParsedRow(parsed.cells :+ Cell.Open, parsed.guards :+ guard))
  case _ => Left(AocError.ParseError(
      filename,
      s"line ${row + 1}: invalid map character '$char' at column ${col + 1}",
    ))
end appendChar

/** The facing direction denoted by a valid guard marker character. */
private def directionOf(char: Char): Direction = char match
  case '^' => Direction.Up
  case '>' => Direction.Right
  case 'v' => Direction.Down
  case _   => Direction.Left

/** Require exactly one guard marker across all parsed rows. */
private def uniqueGuard(filename: String, guards: Seq[Guard]): Either[AocError, Guard] =
  guards match
    case Seq(guard) => Right(guard)
    case Seq()      => Left(AocError.ParseError(filename, "expected a guard marker"))
    case _          => Left(AocError.ParseError(filename, "expected exactly one guard marker"))
