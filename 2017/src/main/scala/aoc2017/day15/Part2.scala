package aoc2017.day15

/** Count matches where A yields multiples of 4 and B yields multiples of 8, over 5M pairs. */
def part2(input: Input): Int = countMatches(input, 5000000, _ % 4 == 0, _ % 8 == 0)
