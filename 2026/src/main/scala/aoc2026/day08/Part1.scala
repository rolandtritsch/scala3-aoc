package aoc2026.day08

import aoc2026.util.AocError

/** The password selected from the extended seed. */
def part1(puzzle: Puzzle): Either[AocError, String] = password(puzzle)
