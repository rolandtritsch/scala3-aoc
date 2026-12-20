package aoc2020.day10

/** Count distinct arrangements that connect the outlet to the device. */
def part2(input: Input): BigInt =
  val ratings = input.adapters.map(joltageValue).sorted
  // `validate` guarantees at least one adapter, so the sorted list is non-empty.
  val chain = 0 +: ratings :+ (ratings.last + 3)
  // Each entry keeps only ratings that can follow the previous ones within three jolts.
  val ways = chain.foldLeft(Vector.empty[(Int, BigInt)]) { (memo, rating) =>
    val count =
      if rating == 0 then BigInt(1)
      else memo.collect { case (previous, waysHere) if rating - previous <= 3 => waysHere }.sum
    memo :+ (rating -> count)
  }
  // The chain always contains the outlet and the device, so `ways` is non-empty.
  ways.last._2
end part2
