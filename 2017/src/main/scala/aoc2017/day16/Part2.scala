package aoc2017.day16

import scala.annotation.tailrec

/** The number of full dances requested in part two. */
val totalDances: Long = 1000000000L

/** The final order after performing the whole dance one billion times. */
def part2(moves: Seq[Move]): String = danceTimes(moves, programCount, totalDances)

/** Perform the whole dance `times` times on a line of `size` programs. */
def danceTimes(moves: Seq[Move], size: Int, times: Long): String =
  val initial = programNames.take(size).mkString

  def applyMove(line: String, move: Move): String = move match
    case Move.Spin(spinSize) => line.takeRight(spinSize) + line.dropRight(spinSize)
    case Move.Exchange(a, b) => line.updated(a, line(b)).updated(b, line(a))
    case Move.Partner(a, b)  =>
      val i = line.indexOf(a)
      val j = line.indexOf(b)
      line.updated(i, b).updated(j, a)
  end applyMove

  def applyDance(line: String): String = moves.foldLeft(line)(applyMove)

  @tailrec
  def findPeriod(line: String, step: Long): Long =
    if step > 0 && line == initial then step else findPeriod(applyDance(line), step + 1)

  val period = findPeriod(initial, 0)
  val remaining = (times % period).toInt

  @tailrec
  def repeat(line: String, count: Int): String =
    if count == 0 then line else repeat(applyDance(line), count - 1)

  repeat(initial, remaining)
end danceTimes
