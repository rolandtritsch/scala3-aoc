package aoc2021.day04

import aoc2021.util.AocError

/** Find the last board to win as numbers are drawn and return its winning score. */
def part2(input: Input): Either[AocError, Long] =
  lastWinningDraw(input.draws, input.boards.toVector, Set.empty)
    .toRight(AocError.ValidationError("no board wins after all numbers are drawn"))
    .map { case (board, calledNumber, called) => unmarkedSum(board, called) * calledNumber.toLong }

/** Drop boards as they win and keep drawing until no board is left playing. */
@scala.annotation.tailrec
private def lastWinningDraw(
    draws: Seq[Int],
    boards: Vector[Board],
    called: Set[Int],
): Option[(Board, Int, Set[Int])] = draws match
  case Nil          => None
  case draw +: rest =>
    val updated = called + draw
    val (wonNow, stillPlaying) = boards.partition(hasWinningLine(_, updated))
    if stillPlaying.isEmpty then wonNow.lastOption.map(board => (board, draw, updated))
    else lastWinningDraw(rest, stillPlaying, updated)
end lastWinningDraw
