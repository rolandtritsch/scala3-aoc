package aoc2022.day22

import aoc2022.util.AocError

/** The validated board, path instructions, and folded cube for one password entry. */
final case class Input(board: Board, path: Seq[Instruction], cube: Cube)
end Input

/** Parse the board map, blank separator, and path into validated domain values. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = dropTrailingBlankLines(input.linesIterator.toSeq)
  lines.indexWhere(_.trim.isEmpty) match
    case -1 => Left(AocError.ParseError(filename, "expected a blank line between board and path"))
    case separatorIndex =>
      for
        board <- parseBoard(filename, lines.take(separatorIndex))
        path <- parsePath(filename, lines.drop(separatorIndex + 1))
        cube <- parseCube(filename, board)
      yield Input(board, path, cube)
end parse

private def dropTrailingBlankLines(lines: Seq[String]): Seq[String] = lines.reverse
  .dropWhile(_.trim.isEmpty).reverse

private def parseBoard(filename: String, lines: Seq[String]): Either[AocError, Board] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one board row"))
  else if lines.exists(_.trim.isEmpty) then
    Left(AocError.ParseError(filename, "board rows must not be blank"))
  else
    val width = lines.map(_.length).max
    for
      tiles <- parseTiles(filename, lines, width)
      start <- findStart(filename, tiles)
    yield Board(tiles, start)
end parseBoard

private def parseTiles(
    filename: String,
    lines: Seq[String],
    width: Int,
): Either[AocError, Map[Position, Tile]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Map[Position, Tile]]](Right(Map.empty)) { case (result, (line, row)) =>
    for
      tiles <- result
      parsed <- parseRow(filename, line, row, width)
    yield tiles ++ parsed
  }
end parseTiles

private def parseRow(
    filename: String,
    line: String,
    row: Int,
    width: Int,
): Either[AocError, Seq[(Position, Tile)]] =
  val padded = line + " " * (width - line.length)
  padded.zipWithIndex.foldLeft[Either[AocError, Seq[(Position, Tile)]]](Right(Seq.empty)) {
    case (result, (' ', _))      => result
    case (result, ('.', column)) => result.map(_ :+ (Position(row, column) -> Tile.Open))
    case (result, ('#', column)) => result.map(_ :+ (Position(row, column) -> Tile.Wall))
    case (_, (char, column))     => Left(AocError.ParseError(
        filename,
        s"row ${row + 1}, column ${column + 1}: invalid board character '$char'",
      ))
  }
end parseRow

private def findStart(filename: String, tiles: Map[Position, Tile]): Either[AocError, Position] =
  val topRowOpen = tiles.toSeq
    .collect { case (position, Tile.Open) if position.row == 0 => position }
  topRowOpen.minByOption(_.column)
    .toRight(AocError.ParseError(filename, "expected an open tile on the top board row"))

private def parsePath(filename: String, lines: Seq[String]): Either[AocError, Seq[Instruction]] =
  val pathLines = lines.map(_.trim).filter(_.nonEmpty)
  pathLines match
    case Seq(raw) =>
      if raw.matches("[0-9]+([LR][0-9]+)*") then parseTokens(filename, tokenize(raw))
      else Left(AocError.ParseError(filename, s"invalid path '$raw'"))
    case Seq() => Left(AocError.ParseError(filename, "expected a path after the blank line"))
    case _     => Left(AocError.ParseError(filename, "expected a single path line"))
end parsePath

private val PathToken = "([0-9]+|[LR])".r

private def tokenize(raw: String): Seq[String] = PathToken.findAllIn(raw).toSeq

private def parseTokens(filename: String, tokens: Seq[String]): Either[AocError, Seq[Instruction]] =
  tokens.foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) { case (result, token) =>
    result.flatMap { instructions =>
      token match
        case "L"    => Right(instructions :+ Instruction.Turn(TurnDirection.Left))
        case "R"    => Right(instructions :+ Instruction.Turn(TurnDirection.Right))
        case digits => digits.toIntOption.filter(_ > 0)
            .toRight(AocError.ParseError(filename, s"invalid move length '$digits'"))
            .map(steps => instructions :+ Instruction.Move(steps))
    }
  }
end parseTokens
