package aoc2020.day10

/** Multiply 1-jolt and 3-jolt differences along the chain using every adapter. */
def part1(input: Input): Int =
  val ratings = input.adapters.map(joltageValue).sorted
  // `validate` guarantees at least one adapter, so the sorted list is non-empty.
  val chain = 0 +: ratings :+ (ratings.last + 3)
  val differences = chain.sliding(2).collect { case Seq(lower, higher) => higher - lower }.toSeq
  differences.count(_ == 1) * differences.count(_ == 3)
end part1
