package aoc2022.day04

/** Count pairs in which the two Elves' ranges overlap in at least one section. */
def part2(input: Input): Int = input.pairs.count(pair => rangesOverlap(pair.first, pair.second))

private def rangesOverlap(first: SectionRange, second: SectionRange): Boolean =
  sectionIdValue(first.first) <= sectionIdValue(second.last) &&
    sectionIdValue(second.first) <= sectionIdValue(first.last)
