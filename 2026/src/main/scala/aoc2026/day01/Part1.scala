package aoc2026.day01

/** Multiply together the three container IDs that appear most often in the list. */
def part1(ids: Seq[ContainerId]): Long = mostCommonIds(ids).map(containerIdValue).map(_.toLong)
  .product
