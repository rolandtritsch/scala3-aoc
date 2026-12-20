package aoc2020.day15

/** Compute the number spoken on `targetTurn` of the memory game.
  *
  * `lastSpoken(number)` stores the most recent 1-based turn on which `number` was spoken, with 0
  * meaning unseen. The array grows only to the largest number that can be spoken by `targetTurn`.
  */
def spokenNumberAt(input: Input, targetTurn: Int): SpokenNumber =
  val numbers = input.startingNumbers.map(spokenNumberValue).take(targetTurn)
  val maxNumber = numbers.foldLeft(targetTurn)(math.max)
  val lastSpoken = Array.fill(maxNumber + 1)(0)
  val (lastNumber, previousTurn) = numbers.zipWithIndex
    .foldLeft((0, 0)) { case (_, (number, index)) =>
      val turn = index + 1
      val previous = lastSpoken(number)
      lastSpoken(number) = turn
      (number, previous)
    }

  @scala.annotation.tailrec
  def loop(turn: Int, current: Int, previous: Int): Int =
    if turn > targetTurn then current
    else
      val next = if previous == 0 then 0 else (turn - 1) - previous
      val nextPrevious = lastSpoken(next)
      lastSpoken(next) = turn
      loop(turn + 1, next, nextPrevious)
  end loop

  spokenNumber(loop(numbers.length + 1, lastNumber, previousTurn))
end spokenNumberAt
