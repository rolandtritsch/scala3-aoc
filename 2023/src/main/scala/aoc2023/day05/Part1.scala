package aoc2023.day05

/** Smallest final location reached by any of the initial seed numbers. */
def part1(almanac: Almanac): Long = almanac.seeds.map(seed => locationOf(almanac, seed)).min
