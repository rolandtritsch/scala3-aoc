package aoc2020.day22

/** Winning player's score after Recursive Combat. */
def part2(input: Input): Long =
  val (_, player1, player2) = playGame(input.player1, input.player2)
  val winningDeck = if player1.nonEmpty then player1 else player2
  score(winningDeck)

/** Play one Recursive Combat game; returns the winner and the final decks. */
private def playGame(player1: Seq[Card], player2: Seq[Card]): (Winner, Seq[Card], Seq[Card]) =
  loop(player1, player2, Set.empty)

private def loop(
    player1: Seq[Card],
    player2: Seq[Card],
    seen: Set[(Seq[Card], Seq[Card])],
): (Winner, Seq[Card], Seq[Card]) = (player1, player2) match
  case (card1 +: rest1, card2 +: rest2) =>
    if seen.contains((player1, player2)) then (Winner.Player1, player1, player2)
    else
      val winner =
        if rest1.length >= cardValue(card1) && rest2.length >= cardValue(card2) then
          val (subWinner, _, _) =
            playGame(rest1.take(cardValue(card1)), rest2.take(cardValue(card2)))
          subWinner
        else if cardValue(card1) > cardValue(card2) then Winner.Player1
        else Winner.Player2
      val nextSeen = seen + ((player1, player2))
      winner match
        case Winner.Player1 => loop(rest1 :+ card1 :+ card2, rest2, nextSeen)
        case Winner.Player2 => loop(rest1, rest2 :+ card2 :+ card1, nextSeen)
  case _ =>
    if player1.isEmpty then (Winner.Player2, player1, player2)
    else (Winner.Player1, player1, player2)
end loop
