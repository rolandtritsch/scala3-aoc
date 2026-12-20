package aoc2020.day22

/** Winning deck score: each card counts its value times its 1-based position from the bottom. */
private[day22] def score(deck: Seq[Card]): Long = deck.reverse.zipWithIndex
  .map { case (value, index) => cardValue(value).toLong * (index + 1) }.sum
