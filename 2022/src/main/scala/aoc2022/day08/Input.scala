package aoc2022.day08

import aoc2022.util.AocError

/** Parse and validate the forest map from raw input. */
def parse(filename: String, input: String): Either[AocError, Forest] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    heights <- parseHeights(filename, grid)
  yield Forest(grid.size, grid.headOption.fold(0)(_.length), heights)
end parse

/** Reject empty and ragged grids. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a forest map"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "forest rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every forest row must have the same length"))
      else Right(lines)
end validateShape

/** Parse every tree height into its position. */
private def parseHeights(
    filename: String,
    grid: Seq[String],
): Either[AocError, Map[Position, Height]] = grid.zipWithIndex
  .foldLeft[Either[AocError, Map[Position, Height]]](Right(Map.empty)) {
    case (result, (line, row)) => line.zipWithIndex
        .foldLeft(result) { case (heights, (char, column)) =>
          for
            acc <- heights
            height <- parseHeight(filename, row, column, char)
          yield acc.updated(Position(row, column), height)
        }
  }
end parseHeights
