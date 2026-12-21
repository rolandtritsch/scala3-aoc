package aoc2022.day12

import aoc2022.util.AocError

private val elevationChars: Set[Char] = ('a' to 'z').toSet

/** Parse and validate the heightmap from raw input. */
def parse(filename: String, input: String): Either[AocError, Heightmap] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    heights <- parseCells(filename, grid)
    start <- singleMark(filename, grid, 'S', "start")
    end <- singleMark(filename, grid, 'E', "goal")
  yield Heightmap(grid.size, grid.headOption.fold(0)(_.length), heights, start, end)
end parse

/** Reject empty and ragged grids. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a heightmap"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "heightmap rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every heightmap row must have the same length"))
      else Right(lines)
end validateShape

/** Parse every square into its elevation, mapping S to a and E to z. */
private def parseCells(
    filename: String,
    grid: Seq[String],
): Either[AocError, Map[Position, Height]] = grid.zipWithIndex
  .foldLeft[Either[AocError, Map[Position, Height]]](Right(Map.empty)) {
    case (result, (line, row)) => line.zipWithIndex
        .foldLeft(result) { case (cells, (char, column)) =>
          for
            acc <- cells
            height <- parseCell(filename, row, column, char)
          yield acc.updated(Position(row, column), height)
        }
  }
end parseCells

/** Translate one map character into its elevation. */
private def parseCell(
    filename: String,
    row: Int,
    column: Int,
    char: Char,
): Either[AocError, Height] = char match
  case 'S'                             => Right(Height(0))
  case 'E'                             => Right(Height(25))
  case c if elevationChars.contains(c) => Right(Height(c - 'a'))
  case _                               => Left(
      AocError
        .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
    )
end parseCell

/** Find the single position marked with the given symbol. */
private def singleMark(
    filename: String,
    grid: Seq[String],
    mark: Char,
    label: String,
): Either[AocError, Position] =
  val found = grid.zipWithIndex.flatMap { case (line, row) =>
    line.zipWithIndex.collect { case (char, column) if char == mark => Position(row, column) }
  }
  found match
    case Seq(position) => Right(position)
    case Seq()         => Left(AocError.ParseError(filename, s"heightmap has no $label '$mark'"))
    case _ => Left(AocError.ParseError(filename, s"heightmap has several $label '$mark' marks"))
end singleMark
