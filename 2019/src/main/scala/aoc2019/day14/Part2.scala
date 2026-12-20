package aoc2019.day14

import scala.annotation.tailrec

/** Maximum FUEL producible from 1 trillion ORE. */
def part2(reactions: Reactions): Long =
  val oreAvailable = 1_000_000_000_000L

  @tailrec
  def upperBound(candidate: Long): Long =
    if oreRequired(reactions, candidate) > oreAvailable then candidate
    else upperBound(candidate * 2)

  @tailrec
  def binarySearch(low: Long, high: Long): Long =
    if low > high then high
    else
      val mid = low + (high - low) / 2
      if oreRequired(reactions, mid) <= oreAvailable then binarySearch(mid + 1, high)
      else binarySearch(low, mid - 1)
  end binarySearch

  binarySearch(0L, upperBound(1L) - 1)
end part2
