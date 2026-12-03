package aoc2018.day04

/** @return
  *   the guard id times the minute that guard is asleep most often, choosing the guard with the
  *   most total sleep.
  */
def part1(input: Input): Int =
  val asleep = sleepMinutesByGuard(input.records)
  val (guardId, minutes) = asleep.maxBy { case (_, counts) => counts.sum }
  guardId * minutes.zipWithIndex.maxBy { case (count, _) => count }._2
