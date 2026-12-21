package aoc2022.day19

/** Product of the most geodes openable in 32 minutes for the first three blueprints. */
def part2(input: Input): Long = input.blueprints.take(3)
  .map(blueprint => maxGeodes(blueprint, 32).toLong).product
