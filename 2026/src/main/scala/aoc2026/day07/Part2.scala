package aoc2026.day07

import aoc2026.util.AocError

/** The coordinates of the X derived from the location instructions. */
def part2(puzzle: Puzzle): Either[AocError, Position] =
  determinePosition(puzzle.instructions, xLocation)
    .toRight(AocError.ValidationError("could not resolve the X's coordinates"))
