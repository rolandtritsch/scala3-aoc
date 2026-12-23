package aoc2026.day09

import aoc2026.util.AocError

/** Parse the mainboard sketch, ignoring blank lines. */
def parse(filename: String, input: String): Either[AocError, Board] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one board row"))
  else if lines.distinctBy((line, _) => line.length).size > 1 then
    Left(AocError.ParseError(filename, "board rows must all have the same width"))
  else
    lines.foldLeft[Either[AocError, Vector[Vector[Cell]]]](Right(Vector.empty)) {
      case (acc, (line, lineNumber)) => acc
          .flatMap(rows => parseRow(filename, line, lineNumber).map(rows :+ _))
    }.map(rows => Board(rows))
end parse

/** Parse one board row into cells, rejecting unknown tiles. */
private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Vector[Cell]] = line.zipWithIndex
  .foldLeft[Either[AocError, Vector[Cell]]](Right(Vector.empty)) { case (acc, (char, index)) =>
    acc.flatMap(cells => parseCell(filename, char, lineNumber, index + 1).map(cells :+ _))
  }
end parseRow

/** Translate one input character into its cell. */
private def parseCell(
    filename: String,
    char: Char,
    lineNumber: Int,
    column: Int,
): Either[AocError, Cell] = char match
  case '#'   => Right(Cell.Obstruction)
  case '.'   => Right(Cell.Damaged)
  case '|'   => Right(Cell.Trace(TraceShape.Vertical))
  case '-'   => Right(Cell.Trace(TraceShape.Horizontal))
  case 'F'   => Right(Cell.Trace(TraceShape.CornerDownRight))
  case '7'   => Right(Cell.Trace(TraceShape.CornerDownLeft))
  case 'L'   => Right(Cell.Trace(TraceShape.CornerUpRight))
  case 'J'   => Right(Cell.Trace(TraceShape.CornerUpLeft))
  case other =>
    Left(AocError.ParseError(filename, s"line $lineNumber column $column: unknown tile '$other'"))
end parseCell
