package aoc2020.day15

/** A non-negative number spoken during the memory game. */
opaque type SpokenNumber = Int

private[day15] def spokenNumber(value: Int): SpokenNumber = value

private[day15] def spokenNumberValue(number: SpokenNumber): Int = number
