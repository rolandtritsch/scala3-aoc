package aoc2023.day16

import aoc2023.util.AocError

/** Parse and validate the contraption layout from raw input. */
def parse(filename: String, input: String): Either[AocError, Contraption] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    tiles <- parseTiles(filename, grid)
  yield Contraption(grid.length, grid.headOption.fold(0)(_.length), tiles)
end parse

/** Reject empty and ragged layouts. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a contraption layout"))
    case Some(first) =>
      if first.isEmpty then
        Left(AocError.ParseError(filename, "contraption rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every contraption row must have the same length"))
      else Right(lines)
end validateShape

/** Translate every character into its tile. */
private def parseTiles(filename: String, grid: Seq[String]): Either[AocError, Map[Position, Tile]] =
  grid.zipWithIndex.foldLeft[Either[AocError, Map[Position, Tile]]](Right(Map.empty)) {
    case (result, (line, row)) => line.zipWithIndex
        .foldLeft(result) { case (tiles, (char, column)) =>
          for
            acc <- tiles
            tile <- parseTile(filename, row, column, char)
          yield acc.updated(Position(row, column), tile)
        }
  }
end parseTiles

/** Translate one layout character into a tile. */
private def parseTile(filename: String, row: Int, column: Int, char: Char): Either[AocError, Tile] =
  char match
    case '.'  => Right(Tile.Empty)
    case '/'  => Right(Tile.MirrorSlash)
    case '\\' => Right(Tile.MirrorBackslash)
    case '|'  => Right(Tile.VerticalSplitter)
    case '-'  => Right(Tile.HorizontalSplitter)
    case _    => Left(
        AocError
          .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
      )
end parseTile
