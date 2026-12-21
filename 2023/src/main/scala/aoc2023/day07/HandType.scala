package aoc2023.day07

/** The seven Camel Cards hand categories, ordered from strongest to weakest. */
enum HandType(val strength: Int):
  case FiveOfAKind extends HandType(6)
  case FourOfAKind extends HandType(5)
  case FullHouse extends HandType(4)
  case ThreeOfAKind extends HandType(3)
  case TwoPair extends HandType(2)
  case OnePair extends HandType(1)
  case HighCard extends HandType(0)
end HandType
