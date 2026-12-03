package aoc2018.day12

/** Sum of the numbered pots that contain a plant after fifty billion generations.
  *
  * Direct simulation is impossible, but the row of plants eventually enters a steady state: the
  * relative arrangement stops changing and each further generation shifts the whole pattern exactly
  * one pot to the right. Once that steady shift is detected we extrapolate the remaining
  * generations by adding a constant per generation to the running sum.
  */
def part2(garden: Garden): Long =
  val totalGenerations = 50000000000L
  val start = positions(garden.initial)
  steadyState(start, spreadPatterns(garden), totalGenerations)

/** Sum of the plant positions across `total` generations, extrapolating the steady-state shift.
  *
  * An empty row has no plants and no shift, so its sum stays zero.
  */
private def steadyState(start: Set[Int], spreadPatterns: Set[Vector[Pot]], total: Long): Long =
  if start.isEmpty then 0L else advance(0L, start, potSum(start), total, spreadPatterns)

/** Step generation by generation, stopping once the next row is the previous row shifted one pot to
  * the right. From that generation on every step adds the same per-generation delta to the sum, so
  * the final sum is a closed-form extrapolation.
  */
private def advance(
    generation: Long,
    plants: Set[Int],
    runningSum: Long,
    total: Long,
    spreadPatterns: Set[Vector[Pot]],
): Long =
  if generation == total then runningSum
  else
    val next = nextGeneration(plants, spreadPatterns)
    val nextSum = potSum(next)
    if next == plants.map(_ + 1) then
      val delta = nextSum - runningSum
      runningSum + (total - generation) * delta
    else advance(generation + 1, next, nextSum, total, spreadPatterns)
end advance

/** Sum of the plant positions as a `Long`, so fifty billion generations stay in range. */
private def potSum(plants: Set[Int]): Long = plants.foldLeft(0L)((acc, pot) => acc + pot.toLong)
