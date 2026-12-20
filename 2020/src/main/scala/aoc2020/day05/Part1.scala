package aoc2020.day05

/** Highest seat ID in the list. `parse` guarantees the list is non-empty. */
def part1(input: Input): Int = input.passes.map(pass => seatIdValue(seatId(pass))).max
