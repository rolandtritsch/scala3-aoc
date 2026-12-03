package aoc2018.day17

/** @return the number of settled water tiles left once the spring has run dry. */
def part2(input: Input): Int =
  val grid = simulate(input)
  grid.settledCount(input.minY, input.maxY)
