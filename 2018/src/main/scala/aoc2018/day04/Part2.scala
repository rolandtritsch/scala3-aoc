package aoc2018.day04

/** @return
  *   the guard id times the minute when any guard was asleep most often, across all guards.
  */
def part2(input: Input): Int =
  val asleep = sleepMinutesByGuard(input.records)
  val (guardId, minute, _) = asleep.toSeq.map { case (guard, counts) =>
    val (count, index) = counts.zipWithIndex.maxBy { case (number, _) => number }
    (guard, index, count)
  }.maxBy { case (_, _, count) => count }
  guardId * minute
end part2
