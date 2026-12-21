package aoc2023.day07

/** One Camel Cards playing card, ordered by its strength from 2 (weakest) to A (strongest). */
enum Card(val strength: Int):
  case Two extends Card(0)
  case Three extends Card(1)
  case Four extends Card(2)
  case Five extends Card(3)
  case Six extends Card(4)
  case Seven extends Card(5)
  case Eight extends Card(6)
  case Nine extends Card(7)
  case Ten extends Card(8)
  case Jack extends Card(9)
  case Queen extends Card(10)
  case King extends Card(11)
  case Ace extends Card(12)
end Card

private val cardsByChar: Map[Char, Card] = Map(
  '2' -> Card.Two,
  '3' -> Card.Three,
  '4' -> Card.Four,
  '5' -> Card.Five,
  '6' -> Card.Six,
  '7' -> Card.Seven,
  '8' -> Card.Eight,
  '9' -> Card.Nine,
  'T' -> Card.Ten,
  'J' -> Card.Jack,
  'Q' -> Card.Queen,
  'K' -> Card.King,
  'A' -> Card.Ace,
)

/** Translate a card character into its domain card, rejecting anything else. */
private[day07] def parseCard(char: Char): Option[Card] = cardsByChar.get(char)
