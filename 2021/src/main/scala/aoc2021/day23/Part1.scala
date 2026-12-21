package aoc2021.day23

import aoc2021.util.AocError

/** Find the least energy to organize the amphipods in a two-slot-deep burrow. */
def part1(input: Input): Either[AocError, Long] = minimumEnergy(input)
