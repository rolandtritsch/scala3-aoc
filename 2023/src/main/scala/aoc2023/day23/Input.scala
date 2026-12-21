package aoc2023.day23

import aoc2023.util.AocError

/** Parse and validate the hiking map from raw input. */
def parse(filename: String, input: String): Either[AocError, TrailMap] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    tiles <- parseTiles(filename, grid)
    start <- singlePathTile(filename, grid, 0, "start")
    goal <- singlePathTile(filename, grid, grid.length - 1, "goal")
  yield TrailMap(grid.length, grid.headOption.fold(0)(_.length), tiles, start, goal)
end parse

/** Reject empty and ragged maps. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a trail map"))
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
    case '#' => Right(Tile.Wall)
    case '.' => Right(Tile.Path)
    case '^' => Right(Tile.Slope(Direction.Up))
    case 'v' => Right(Tile.Slope(Direction.Down))
    case '<' => Right(Tile.Slope(Direction.Left))
    case '>' => Right(Tile.Slope(Direction.Right))
    case _   => Left(
        AocError
          .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
      )
end parseTile

/** The single path tile on the given row, rejecting missing or repeated tiles. */
private def singlePathTile(
    filename: String,
    grid: Seq[String],
    row: Int,
    label: String,
): Either[AocError, Position] =
  val positions = grid.lift(row).toSeq
    .flatMap(line => line.zipWithIndex.collect { case ('.', column) => Position(row, column) })
  positions match
    case Seq(position) => Right(position)
    case Seq() => Left(AocError.ParseError(filename, s"row ${row + 1} has no path tile for $label"))
    case _     =>
      Left(AocError.ParseError(filename, s"row ${row + 1} has several path tiles for $label"))
end singlePathTile
