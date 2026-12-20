package aoc2020.day03

/** The five slopes part 2 traverses. */
private val part2Slopes: Seq[Slope] = Seq(
  Slope(right = 1, down = 1),
  Slope(right = 3, down = 1),
  Slope(right = 5, down = 1),
  Slope(right = 7, down = 1),
  Slope(right = 1, down = 2),
)

/** Multiply the trees encountered on every slope of part 2. */
def part2(input: Input): Long = part2Slopes.map(slope => treesOnSlope(input, slope).toLong).product
