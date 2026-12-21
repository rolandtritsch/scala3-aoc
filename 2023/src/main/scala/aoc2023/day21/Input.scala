package aoc2023.day21

import aoc2023.util.AocError

/** Parse and validate the garden map from raw input. */
def parse(filename: String, input: String): Either[AocError, Garden] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    tiles <- parseTiles(filename, grid)
    start <- singleStart(filename, grid)
  yield Garden(grid.length, grid.headOption.fold(0)(_.length), tiles, start)
end parse

/** Reject empty and ragged maps. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a garden map"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "map rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every map row must have the same length"))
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

/** Translate one map character into a tile. */
private def parseTile(filename: String, row: Int, column: Int, char: Char): Either[AocError, Tile] =
  char match
    case '.' | 'S' => Right(Tile.Plot)
    case '#'       => Right(Tile.Rock)
    case _         => Left(
        AocError
          .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
      )
end parseTile

/** The single starting position, rejecting a missing or repeated start. */
private def singleStart(filename: String, grid: Seq[String]): Either[AocError, Position] =
  val starts = grid.zipWithIndex.flatMap { (line, row) =>
    line.zipWithIndex.collect { case ('S', column) => Position(row, column) }
  }
  starts match
    case Seq(position) => Right(position)
    case Seq()         => Left(AocError.ParseError(filename, "map has no start position"))
    case _             => Left(AocError.ParseError(filename, "map has several start positions"))
end singleStart
