package aoc2021.day04

import aoc2021.util.AocError

/** Find the first board to win as numbers are drawn and return its winning score. */
def part1(input: Input): Either[AocError, Long] =
  // Iterators keep the cumulative draw sets lazy so scanning stops at the first winning board.
  val states = input.draws.iterator
    .scanLeft((Set.empty[Int], 0))((state, number) => (state._1 + number, number)).drop(1)
  val winner = states.flatMap { case (called, lastCalled) =>
    input.boards.iterator.find(hasWinningLine(_, called)).map(board => (board, lastCalled, called))
  }.nextOption()
  winner match
    case Some((board, lastCalled, called)) => Right(unmarkedSum(board, called) * lastCalled.toLong)
    case None => Left(AocError.ValidationError("no board wins after all numbers are drawn"))
end part1
