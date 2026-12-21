package aoc2021.day21

import aoc2021.util.AocError

/** The validated starting positions of both players. */
final case class Input(player1: Position, player2: Position)
end Input

/** Parse the two "Player N starting position: X" lines. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.trim.linesIterator.map(_.trim).toSeq
  lines match
    case Seq(firstLine, secondLine) =>
      for
        first <- parsePlayerLine(filename, firstLine, 1)
        second <- parsePlayerLine(filename, secondLine, 2)
      yield Input(first, second)
    case _ => Left(AocError.ParseError(filename, s"expected 2 player lines, found ${lines.length}"))
end parse

private def parsePlayerLine(
    filename: String,
    line: String,
    playerNumber: Int,
): Either[AocError, Position] = line.split(":", -1).toSeq match
  case Seq(label, value) if label.trim == s"Player $playerNumber starting position" =>
    parsePosition(value).toRight(AocError.ParseError(
      filename,
      s"player $playerNumber starting position: expected a value from 1 to $positionCount, found '${value
          .trim}'",
    ))
  case _ => Left(AocError.ParseError(
      filename,
      s"player $playerNumber line: expected 'Player $playerNumber starting position: X', found '$line'",
    ))
end parsePlayerLine
