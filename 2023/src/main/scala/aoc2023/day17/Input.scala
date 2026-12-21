package aoc2023.day17

import aoc2023.util.AocError

/** Parse and validate the heat-loss map from raw input. */
def parse(filename: String, input: String): Either[AocError, HeatMap] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    losses <- parseLosses(filename, grid)
  yield HeatMap(grid.length, grid.headOption.fold(0)(_.length), losses)
end parse

/** Reject empty and ragged maps. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a heat-loss map"))
    case Some(first) =>
      if first.isEmpty then
        Left(AocError.ParseError(filename, "heat-loss map rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every heat-loss map row must have the same length"))
      else Right(lines)
end validateShape

/** Translate every character into the heat loss of entering its block. */
private def parseLosses(filename: String, grid: Seq[String]): Either[AocError, Map[Position, Int]] =
  grid.zipWithIndex.foldLeft[Either[AocError, Map[Position, Int]]](Right(Map.empty)) {
    case (result, (line, row)) => line.zipWithIndex
        .foldLeft(result) { case (losses, (char, column)) =>
          for
            acc <- losses
            loss <- parseLoss(filename, row, column, char)
          yield acc.updated(Position(row, column), loss)
        }
  }
end parseLosses

/** Translate one map character into a single-digit heat loss. */
private def parseLoss(filename: String, row: Int, column: Int, char: Char): Either[AocError, Int] =
  if char >= '0' && char <= '9' then Right(char - '0')
  else
    Left(
      AocError
        .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid heat loss '$char'")
    )
end parseLoss
