package aoc2022.day04

/** Count pairs in which one Elf's range fully contains the other's. */
def part1(input: Input): Int = input.pairs
  .count(pair => rangeContains(pair.first, pair.second) || rangeContains(pair.second, pair.first))
