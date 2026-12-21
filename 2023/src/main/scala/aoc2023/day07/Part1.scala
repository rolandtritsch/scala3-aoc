package aoc2023.day07

/** Total winnings when hands are ranked weakest to strongest under Camel Cards rules. */
def part1(handBids: Seq[HandBid]): Long =
  val ordered = handBids.sortWith((left, right) => compareHands(left.hand, right.hand) < 0)
  ordered.zipWithIndex.map { case (entry, index) => entry.bid * (index + 1).toLong }.sum
