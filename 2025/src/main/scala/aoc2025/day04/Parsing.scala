package aoc2025.day04

import aoc2025.util.AocError

/** Parse the diagram, one grid row per non-blank line, `@` for a roll and `.` for empty. */
def parse(filename: String, input: String): Either[AocError, Diagram] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one diagram row"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Set[Position]]](Right(Set.empty)) {
      case (acc, (line, row)) => acc
          .flatMap(rolls => parseRow(filename, row + 1, row, line).map(rolls ++ _))
    }.map(Diagram.apply)
end parse

/** Collect one row's roll positions, rejecting any cell that is neither a roll nor empty. */
private def parseRow(
    filename: String,
    lineNumber: Int,
    row: Int,
    line: String,
): Either[AocError, Set[Position]] =
  val cells = line.zipWithIndex
  cells.collectFirst { case (cell, _) if cell != '@' && cell != '.' => cell } match
    case Some(invalid) =>
      Left(AocError.ParseError(filename, s"line $lineNumber: invalid diagram cell '$invalid'"))
    case None => Right(cells.collect { case ('@', column) => Position(row, column) }.toSet)
end parseRow
