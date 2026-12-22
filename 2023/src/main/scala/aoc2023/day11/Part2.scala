package aoc2023.day11

/** Expansion factor for part 2: each empty row and column is replaced with one million lines. */
private val part2Expansion: Long = 1_000_000L

/** Sum of shortest-path lengths between every pair of galaxies once each empty row and column is
  * stretched to one million times its original size.
  */
def part2(universe: Universe): Long = shortestPathSum(universe, part2Expansion)
