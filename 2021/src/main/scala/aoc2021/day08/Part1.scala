package aoc2021.day08

/** Segment counts unique to digits 1 (2), 4 (4), 7 (3), and 8 (7). */
private val uniqueDigitSizes: Set[Int] = Set(2, 3, 4, 7)

/** Count output digits identifiable by segment count alone: 1, 4, 7, or 8. */
def part1(input: Input): Int = input.entries.flatMap(_.output)
  .count(output => uniqueDigitSizes.contains(patternSize(output)))
