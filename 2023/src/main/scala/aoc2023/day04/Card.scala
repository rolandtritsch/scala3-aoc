package aoc2023.day04

/** One scratchcard: its sequential number, winning numbers, and numbers you hold. */
final case class Card(id: Int, winningNumbers: Seq[Int], ownedNumbers: Seq[Int])

/** Count the distinct owned numbers that also appear among the winning numbers. */
def matchingCount(card: Card): Int =
  val winning = card.winningNumbers.toSet
  card.ownedNumbers.distinct.count(winning.contains)

/** Point value: zero matches are worth nothing, otherwise the first match is 1 and each later one
  * doubles.
  */
def points(card: Card): Long =
  val matches = matchingCount(card)
  if matches == 0 then 0L else 1L << (matches - 1)
