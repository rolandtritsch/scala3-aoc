package aoc2024.day11

/** Count the stones remaining after blinking seventy-five times. */
def part2(stones: Stones): BigInt = countAfterBlinks(stones, 75)

/** Count the stones after `times` blinks by aggregating equal engraved values into multiplicities.
  */
def countAfterBlinks(stones: Stones, times: Int): BigInt =
  val initial = stones.values.foldLeft(Map.empty[BigInt, Long]) { (counts, stone) =>
    counts.updated(stone, counts.getOrElse(stone, 0L) + 1L)
  }
  (0 until times).foldLeft(initial)((counts, _) => blinkOnce(counts)).values
    .foldLeft(BigInt(0))(_ + _)
end countAfterBlinks

/** Expand one blink over grouped stone counts, summing multiplicities of equal resulting values. */
private def blinkOnce(counts: Map[BigInt, Long]): Map[BigInt, Long] = counts
  .foldLeft(Map.empty[BigInt, Long]) { case (next, (stone, count)) =>
    blinkStone(stone)
      .foldLeft(next)((acc, result) => acc.updated(result, acc.getOrElse(result, 0L) + count))
  }
