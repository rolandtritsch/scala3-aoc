package aoc2020.day03

/** The slope part 1 follows: right 3, down 1. */
private val part1Slope: Slope = Slope(right = 3, down = 1)

/** Count the trees encountered on the right 3, down 1 slope. */
def part1(input: Input): Int = treesOnSlope(input, part1Slope)
