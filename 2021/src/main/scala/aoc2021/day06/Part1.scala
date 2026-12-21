package aoc2021.day06

/** The number of days the submarine lets the lanternfish grow in part 1. */
private val part1Days: Int = 80

/** Count how many lanternfish exist after 80 days of growth. */
def part1(input: Input): Long = schoolSize(simulate(input.school, part1Days))
