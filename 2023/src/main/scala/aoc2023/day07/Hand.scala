package aoc2023.day07

/** A validated five-card Camel Cards hand. */
opaque type Hand = Seq[Card]

/** Build a hand from exactly five cards, otherwise None. */
private[day07] def makeHand(cards: Seq[Card]): Option[Hand] = Option.when(cards.length == 5)(cards)

/** The deal-ordered cards of a hand. */
private[day07] def handCards(hand: Hand): Seq[Card] = hand

/** Classify a hand into its Camel Cards category. */
private[day07] def handType(hand: Hand): HandType =
  val counts = hand.groupBy(identity).values.map(_.length).toSeq.sortBy(-_)
  counts match
    case Seq(5)          => HandType.FiveOfAKind
    case Seq(4, 1)       => HandType.FourOfAKind
    case Seq(3, 2)       => HandType.FullHouse
    case Seq(3, 1, 1)    => HandType.ThreeOfAKind
    case Seq(2, 2, 1)    => HandType.TwoPair
    case Seq(2, 1, 1, 1) => HandType.OnePair
    case _               => HandType.HighCard
end handType

/** Order two hands weakest first by type, then by card labels left to right. */
private[day07] def compareHands(left: Hand, right: Hand): Int =
  val byType = Integer.compare(handType(left).strength, handType(right).strength)
  if byType != 0 then byType else compareCards(handCards(left), handCards(right))

/** Compare two equal-length card sequences left to right by card strength. */
private def compareCards(left: Seq[Card], right: Seq[Card]): Int = left.zip(right)
  .foldLeft(0) { case (result, (l, r)) =>
    if result != 0 then result else Integer.compare(l.strength, r.strength)
  }
