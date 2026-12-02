package aoc2017.day25

import scala.annotation.tailrec
import scala.collection.mutable

/** The diagnostic checksum: the number of 1s on the tape after the machine runs its step budget.
  *
  * The tape is unbounded and starts filled with 0s, so only written positions are stored. The
  * cursor begins at position 0 in the machine's initial state and follows each state's rule for the
  * value it reads until the step budget is exhausted.
  */
def part1(machine: TuringMachine): Int =
  val tape = mutable.Map.empty[Int, Int].withDefaultValue(0)

  @tailrec
  def run(cursor: Int, state: Char, remaining: Int): Unit =
    if remaining == 0 then ()
    else
      val value = tape(cursor)
      val rules = machine.states(state)
      val rule = if value == 0 then rules.onZero else rules.onOne
      tape(cursor) = rule.write
      val nextCursor = rule.move match
        case Direction.Left  => cursor - 1
        case Direction.Right => cursor + 1
      run(nextCursor, rule.next, remaining - 1)
  end run

  run(0, machine.initialState, machine.steps)
  tape.values.count(_ == 1)
end part1
