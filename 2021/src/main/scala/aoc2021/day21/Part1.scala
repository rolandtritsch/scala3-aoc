package aoc2021.day21

import scala.annotation.tailrec

/** The score a player must reach for the game to end. */
private val winningScore: Int = 1000

/** The number of faces on the deterministic die. */
private val dieSides: Int = 100

/** The number of die rolls each player makes on a turn. */
private val rollsPerTurn: Int = 3

/** Sum the three rolls of one turn and return the next die face to be rolled. */
private def rollTurn(dieNext: Int): (Int, Int) =
  val rolls = (0 until rollsPerTurn).map(offset => ((dieNext - 1 + offset) % dieSides) + 1)
  val nextDie = ((dieNext - 1 + rollsPerTurn) % dieSides) + 1
  (rolls.sum, nextDie)

/** Play the deterministic game and multiply the loser's score by the total rolls. */
def part1(input: Input): Long =
  final case class State(
      first: Player,
      second: Player,
      dieNext: Int,
      rollCount: Long,
      firstTurn: Boolean,
  )

  @tailrec
  def loop(state: State): Long =
    if state.first.score >= winningScore then state.second.score.toLong * state.rollCount
    else if state.second.score >= winningScore then state.first.score.toLong * state.rollCount
    else
      val (sum, nextDie) = rollTurn(state.dieNext)
      val nextRollCount = state.rollCount + rollsPerTurn
      if state.firstTurn then
        loop(State(advance(state.first, sum), state.second, nextDie, nextRollCount, false))
      else loop(State(state.first, advance(state.second, sum), nextDie, nextRollCount, true))
  end loop

  loop(State(Player(input.player1, 0), Player(input.player2, 0), 1, 0L, true))
end part1
