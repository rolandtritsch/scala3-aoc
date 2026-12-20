package aoc2020.day01

/** The target sum for the two correcting entries. */
private val part1Target: Int = 2020

/** Multiply the two entries that sum to 2020, if such a pair exists. */
def part1(input: Input): Option[Int] =
  val entries = input.expenses.map(expenseValue)
  val products = entries.zipWithIndex.flatMap { case (first, index) =>
    entries.drop(index + 1).collect {
      case second if first + second == part1Target => first * second
    }
  }
  products.headOption
end part1
