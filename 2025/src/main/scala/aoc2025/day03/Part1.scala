package aoc2025.day03

/** Largest two-battery joltage in a bank, keeping the batteries in their original order.
  *
  * The leading digit must leave at least one battery to its right, so the search for it stops
  * before the final position. Among equal leading digits the earliest wins, which leaves the widest
  * suffix for the trailing digit.
  */
def maxJoltage(bank: BatteryBank): Long =
  val values = bank.joltages.map(Joltage.value)
  val (first, firstIndex) = values.dropRight(1).zipWithIndex
    .maxBy((value, index) => (value, -index))
  val second = values.drop(firstIndex + 1).max
  (first * 10 + second).toLong
end maxJoltage

/** Total output joltage across all banks, turning on exactly two batteries per bank. */
def part1(banks: Seq[BatteryBank]): Long = banks.map(maxJoltage).sum
