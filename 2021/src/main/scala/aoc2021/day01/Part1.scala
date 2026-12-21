package aoc2021.day01

/** Count how many measurements are larger than the immediately preceding measurement. */
def part1(input: Input): Int = countIncreases(input.measurements.map(depthValue))
