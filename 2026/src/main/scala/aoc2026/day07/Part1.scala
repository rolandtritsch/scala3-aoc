package aoc2026.day07

import aoc2026.util.AocError

/** The coordinates of the SHOVEL derived from the location instructions. */
def part1(puzzle: Puzzle): Either[AocError, Position] = resolve(puzzle.instructions)
  .get(shovelLocation)
  .toRight(AocError.ValidationError("could not resolve the SHOVEL's coordinates"))
