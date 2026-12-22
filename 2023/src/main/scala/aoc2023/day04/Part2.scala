package aoc2023.day04

/** Total scratchcards in the pile once every copy won by a matching card is included. */
def part2(cards: Seq[Card]): Long =
  val lastIndex = cards.length - 1
  val piled = cards.zipWithIndex.foldLeft(Vector.fill(cards.length)(1L)) { (counts, entry) =>
    val (card, index) = entry
    val copies = counts(index)
    val targets = (index + 1) to math.min(index + matchingCount(card), lastIndex)
    targets.foldLeft(counts)((updated, target) => updated.updated(target, updated(target) + copies))
  }
  piled.sum
end part2
