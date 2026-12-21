package aoc2023.day11

import aoc2023.util.AocError

/** Parse the cosmic image: one row per line, `#` marks a galaxy and `.` marks empty space.
  *
  * Every row must have the same width and the image must contain at least one galaxy, so the
  * universe handed to the part functions is already rectangular and non-degenerate.
  */
def parse(filename: String, input: String): Either[AocError, Universe] =
  val lines = input.linesIterator.map(_.trim).toSeq
  for
    first <- lines.headOption
      .toRight(AocError.ParseError(filename, "expected at least one image row"))
    width = first.length
    _ <- lines.zipWithIndex.collectFirst {
      case (line, index) if line.length != width =>
        AocError.ParseError(
          filename,
          s"line ${index + 1}: expected $width columns but found ${line.length}",
        )
    }.toLeft(())
    galaxies <- galaxiesIn(filename, lines)
    _ <- Option
      .when(galaxies.isEmpty)(AocError.ParseError(filename, "expected at least one galaxy"))
      .toLeft(())
  yield Universe(galaxies, lines.length, width)
end parse

/** Collect every galaxy in the image, rejecting symbols that are neither empty space nor a galaxy.
  */
private def galaxiesIn(filename: String, lines: Seq[String]): Either[AocError, Seq[Position]] =
  lines.zipWithIndex.foldLeft[Either[AocError, Seq[Position]]](Right(Seq.empty)) {
    case (acc, (line, row)) =>
      for
        galaxies <- acc
        found <- galaxiesInRow(filename, line, row)
      yield galaxies ++ found
  }
end galaxiesIn

/** Collect the galaxies of one image row, reporting the first invalid symbol by position. */
private def galaxiesInRow(
    filename: String,
    line: String,
    row: Int,
): Either[AocError, Seq[Position]] = line.zipWithIndex
  .foldLeft[Either[AocError, Seq[Position]]](Right(Seq.empty)) { case (acc, (symbol, column)) =>
    for
      galaxies <- acc
      galaxy <- symbolToPosition(filename, symbol, Position(row, column))
    yield galaxy.fold(galaxies)(found => galaxies :+ found)
  }
end galaxiesInRow

/** Translate one image symbol into an optional galaxy position. */
private def symbolToPosition(
    filename: String,
    symbol: Char,
    position: Position,
): Either[AocError, Option[Position]] = symbol match
  case '#'   => Right(Some(position))
  case '.'   => Right(None)
  case other => Left(AocError.ParseError(
      filename,
      s"line ${position.row + 1}, column ${position.column + 1}: invalid symbol '$other'",
    ))
end symbolToPosition
