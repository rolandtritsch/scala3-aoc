package aoc2026.day01

/** Multiply together the three container IDs that appear least often in the list. */
def part2(ids: Seq[ContainerId]): Long = leastCommonIds(ids).map(containerIdValue).map(_.toLong)
  .product
