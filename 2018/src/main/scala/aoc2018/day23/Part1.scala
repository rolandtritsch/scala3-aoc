package aoc2018.day23

/** Day 23, part 1: the number of nanobots in range of the nanobot with the largest signal radius.
  *
  * The strongest nanobot is the one with the largest radius. A nanobot is in range of it when the
  * Manhattan distance between their positions does not exceed the strongest nanobot's radius.
  */
def part1(nanobots: Seq[Nanobot]): Int =
  val strongest = nanobots.maxBy(_.r)
  nanobots.count(bot => manhattanDistance(strongest, bot) <= strongest.r)
