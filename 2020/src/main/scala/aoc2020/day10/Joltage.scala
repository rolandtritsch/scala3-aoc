package aoc2020.day10

/** A validated adapter rating in jolts. */
opaque type Joltage = Int

private[day10] def joltage(value: Int): Joltage = value

private[day10] def joltageValue(value: Joltage): Int = value
