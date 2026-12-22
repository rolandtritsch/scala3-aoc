package aoc2024.day11

/** Count the stones remaining after blinking twenty-five times. */
def part1(stones: Stones): Int = blinkTimes(stones, 25).values.size
