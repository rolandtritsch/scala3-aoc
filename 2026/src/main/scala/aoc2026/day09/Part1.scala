package aoc2026.day09

import aoc2026.util.AocError

/** Total print time of every trace that is intact or can be deduced. */
def part1(board: Board): Either[AocError, Long] = deduce(board).map(totalTime)
