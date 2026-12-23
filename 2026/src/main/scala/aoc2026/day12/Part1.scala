package aoc2026.day12

import aoc2026.util.AocError

/** Number of recursive expansions requested by the puzzle. */
private val recursiveExpansions: Int = 8

/** The fewest steps from the leftmost to the rightmost column after eight recursive expansions. */
def part1(schematic: Schematic): Either[AocError, Long] =
  solveShortestPath(schematic, recursiveExpansions)
