package aoc2022.day20

/** Mix the encrypted file once and sum the three grove coordinates. */
def part1(input: Input): Long = groveSum(mix(input.values))
