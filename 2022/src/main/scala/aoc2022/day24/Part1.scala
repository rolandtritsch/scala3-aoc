package aoc2022.day24

/** Fewest minutes to cross the valley from the entrance to the exit. */
def part1(valley: Valley): Option[Int] =
  shortestPath(valley, blizzardMasks(valley), valley.entrance, valley.exit, 0)
