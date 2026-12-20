package aoc2020.day22

/** Winning player's score after Combat: each card counts its value times its 1-based position from
  * the bottom of the winner's final deck.
  */
def part1(input: Input): Long =
  val (player1, player2) = playCombat(input.player1, input.player2)
  val winningDeck = if player1.nonEmpty then player1 else player2
  score(winningDeck)

/** Play rounds until one deck is empty; the winner's cards are placed above the loser's card. */
@scala.annotation.tailrec
private def playCombat(player1: Seq[Card], player2: Seq[Card]): (Seq[Card], Seq[Card]) =
  (player1, player2) match
    case (card1 +: rest1, card2 +: rest2) =>
      if cardValue(card1) > cardValue(card2) then playCombat(rest1 :+ card1 :+ card2, rest2)
      else playCombat(rest1, rest2 :+ card2 :+ card1)
    case _ => (player1, player2)
end playCombat

private def score(deck: Seq[Card]): Long = deck.reverse.zipWithIndex.map { case (value, index) =>
  cardValue(value).toLong * (index + 1)
}.sum
