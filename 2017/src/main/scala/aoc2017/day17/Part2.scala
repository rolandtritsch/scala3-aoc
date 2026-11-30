package aoc2017.day17

import scala.annotation.tailrec

/** The number of insertions the spinlock performs in part two; its last write is this value. */
private val insertionsPart2 = 50000000

/** The value immediately after 0 once the spinlock finishes inserting 50,000,000 values. */
def part2(input: Input): Int =
  @tailrec
  def spin(value: Int, current: Int, size: Int, afterZero: Int): Int =
    if value > insertionsPart2 then afterZero
    else
      val insertAt = (current + input.stepCount) % size + 1
      val nextAfterZero = if insertAt == 1 then value else afterZero
      spin(value + 1, insertAt, size + 1, nextAfterZero)
  end spin

  spin(value = 1, current = 0, size = 1, afterZero = 0)

end part2
