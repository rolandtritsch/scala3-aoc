package aoc2020.day01

/** The target sum for the three correcting entries. */
private val part2Target: Int = 2020

/** Multiply the three entries that sum to 2020, if such a triple exists. */
def part2(input: Input): Option[Int] =
  val entries = input.expenses.map(expenseValue).toIndexedSeq
  val products =
    for
      first <- entries.indices.iterator
      second <- (first + 1 until entries.length).iterator
      third <- (second + 1 until entries.length).iterator
      if entries(first) + entries(second) + entries(third) == part2Target
    yield entries(first) * entries(second) * entries(third)
  products.nextOption()
end part2
