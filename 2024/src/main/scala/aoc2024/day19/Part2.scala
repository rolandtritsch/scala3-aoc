package aoc2024.day19

/** Sum the number of distinct towel arrangements for every design. */
def part2(onsen: Onsen): BigInt = onsen.designs
  .map(design => countWays(onsen.towels, design.stripes)).sum

/** Count distinct segmentations of `stripes` into available towel patterns. */
private def countWays(towels: Seq[Towel], stripes: Seq[Stripe]): BigInt =
  val length = stripes.length
  // ways(i) counts arrangements of the prefix stripes[0 until i]; computed from
  // the start so each index only adds into already-later indices.
  val ways = Array.fill(length + 1)(BigInt(0))
  ways(0) = BigInt(1)
  for index <- 0 until length do
    val matching = towels.filter(towel => matchesAt(stripes, index, towel.pattern))
    matching.foreach(towel => ways(index + towel.pattern.length) += ways(index))
  ways(length)
end countWays
