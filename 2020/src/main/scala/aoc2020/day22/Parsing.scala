package aoc2020.day22

import aoc2020.util.AocError

/** Parse the two "Player N:" sections into validated non-empty decks of distinct positive cards. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.map { case (rawLine, index) =>
    (rawLine.trim, index + 1)
  }.filter { case (line, _) => line.nonEmpty }.toSeq
  lines.headOption match
    case Some(("Player 1:", _)) => splitDecks(filename, lines.tail)
        .flatMap { case (first, second) =>
          for
            player1 <- parseDeck(filename, first)
            player2 <- parseDeck(filename, second)
            validated <- validateDeckPair(filename, player1, player2)
          yield validated
        }
    case Some((line, lineNumber)) => Left(
        AocError.ParseError(filename, s"line $lineNumber: expected \"Player 1:\", got \"$line\"")
      )
    case None => Left(AocError.ParseError(filename, "expected \"Player 1:\" section"))
end parse

private def splitDecks(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, (Seq[(String, Int)], Seq[(String, Int)])] =
  lines.indexWhere { case (line, _) => line == "Player 2:" } match
    case -1    => Left(AocError.ParseError(filename, "expected \"Player 2:\" section"))
    case index => Right((lines.take(index), lines.drop(index + 1)))
end splitDecks

private def parseDeck(filename: String, lines: Seq[(String, Int)]): Either[AocError, Seq[Card]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one card in a deck"))
  else
    lines.foldLeft[Either[AocError, Seq[Card]]](Right(Seq.empty)) {
      case (result, (text, lineNumber)) =>
        for
          cards <- result
          value <- text.toIntOption.filter(_ > 0) match
            case Some(number) => Right(card(number))
            case None         => Left(AocError.ParseError(
                filename,
                s"line $lineNumber: expected a positive card value, got \"$text\"",
              ))
        yield cards :+ value
    }
end parseDeck

private def validateDeckPair(
    filename: String,
    player1: Seq[Card],
    player2: Seq[Card],
): Either[AocError, Input] =
  val values = (player1 ++ player2).map(cardValue)
  if values.distinct.length != values.length then
    Left(AocError.ParseError(filename, "card values must be distinct across both decks"))
  else Right(Input(player1, player2))
end validateDeckPair
