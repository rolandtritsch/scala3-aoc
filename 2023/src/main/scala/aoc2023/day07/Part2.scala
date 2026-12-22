package aoc2023.day07

/** Total winnings ranked with J cards as jokers: wildcards for the type, weakest for ties. */
def part2(handBids: Seq[HandBid]): Long =
  val ordered = handBids
    .sortWith((left, right) => compareHandsWithJokers(left.hand, right.hand) < 0)
  ordered.zipWithIndex.map { case (entry, index) => entry.bid * (index + 1).toLong }.sum

/** Order two hands weakest first, with J as a joker for type and the weakest label for ties. */
private[day07] def compareHandsWithJokers(left: Hand, right: Hand): Int =
  val byType = Integer.compare(jokerHandType(left).strength, jokerHandType(right).strength)
  if byType != 0 then byType
  else compareCardsBy(handCards(left), handCards(right), cardStrengthWithJokers)

/** Classify a hand whose jokers pretend to be the label that makes the strongest type. Every joker
  * joins the largest non-joker group, which maximizes the group size that decides the category; a
  * hand of nothing but jokers is five of a kind.
  */
private[day07] def jokerHandType(hand: Hand): HandType =
  val cards = handCards(hand)
  val jokers = cards.count(_ == Card.Jack)
  descendingCounts(cards.filterNot(_ == Card.Jack)) match
    case Seq()        => HandType.FiveOfAKind
    case top +: other => classifyCounts((top + jokers) +: other)
end jokerHandType

/** Card strength under the joker rule: J sits below 2, every other label keeps its order. */
private[day07] def cardStrengthWithJokers(card: Card): Int = card match
  case Card.Jack => -1
  case other     => other.strength
