package aoc2021.day21

import scala.collection.mutable

/** The score a player must reach for the quantum game to end. */
private val diracWinningScore: Int = 21

/** The three-roll sums of the quantum die with the number of worlds each sum represents. */
private val diracTurnOutcomes: Seq[(Int, Long)] = (1 to 3)
  .flatMap(first => (1 to 3).flatMap(second => (1 to 3).map(third => first + second + third)))
  .groupMapReduce(identity)(_ => 1L)(_ + _).toSeq

/** One quantum game's state: both players and whose turn it is. */
private final case class DiracState(first: Player, second: Player, firstTurn: Boolean)

/** Count the universes in which player 1 and player 2 win from the given state. */
private def diracWins(
    state: DiracState,
    memo: mutable.HashMap[DiracState, (Long, Long)],
): (Long, Long) = memo.get(state).getOrElse {
  val counts = if state.firstTurn then playFirstTurn(state, memo) else playSecondTurn(state, memo)
  memo.update(state, counts)
  counts
}
end diracWins

/** Play player 1's turn, splitting into one branch per die outcome sum. */
private def playFirstTurn(
    state: DiracState,
    memo: mutable.HashMap[DiracState, (Long, Long)],
): (Long, Long) = diracTurnOutcomes
  .foldLeft((0L, 0L)) { case ((winsFirst, winsSecond), (steps, universes)) =>
    val moved = advance(state.first, steps)
    if moved.score >= diracWinningScore then (winsFirst + universes, winsSecond)
    else
      val (turnFirst, turnSecond) = diracWins(DiracState(moved, state.second, false), memo)
      (winsFirst + universes * turnFirst, winsSecond + universes * turnSecond)
  }
end playFirstTurn

/** Play player 2's turn, splitting into one branch per die outcome sum. */
private def playSecondTurn(
    state: DiracState,
    memo: mutable.HashMap[DiracState, (Long, Long)],
): (Long, Long) = diracTurnOutcomes
  .foldLeft((0L, 0L)) { case ((winsFirst, winsSecond), (steps, universes)) =>
    val moved = advance(state.second, steps)
    if moved.score >= diracWinningScore then (winsFirst, winsSecond + universes)
    else
      val (turnFirst, turnSecond) = diracWins(DiracState(state.first, moved, true), memo)
      (winsFirst + universes * turnFirst, winsSecond + universes * turnSecond)
  }
end playSecondTurn

/** Count the universes in which each player wins the quantum game. */
private[day21] def diracWinCounts(input: Input): (Long, Long) =
  val initial = DiracState(Player(input.player1, 0), Player(input.player2, 0), true)
  diracWins(initial, mutable.HashMap.empty)

/** The number of universes in which the player who wins more often is victorious. */
def part2(input: Input): Long =
  val (winsFirst, winsSecond) = diracWinCounts(input)
  winsFirst.max(winsSecond)
