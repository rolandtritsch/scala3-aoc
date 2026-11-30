package aoc2017.day15

/** Count how many of the first 40,000,000 generator pairs match in their lowest 16 bits. */
def part1(input: Input): Int = countMatches(input, 40000000, _ => true, _ => true)
