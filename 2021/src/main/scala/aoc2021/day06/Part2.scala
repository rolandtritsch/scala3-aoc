package aoc2021.day06

/** The number of days the submarine lets the lanternfish grow in part 2. */
private val part2Days: Int = 256

/** Count how many lanternfish exist after 256 days of growth. */
def part2(input: Input): Long = schoolSize(simulate(input.school, part2Days))
