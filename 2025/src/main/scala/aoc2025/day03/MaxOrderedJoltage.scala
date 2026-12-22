package aoc2025.day03

/** Largest number obtainable by turning on exactly `count` batteries while keeping their order.
  *
  * At each digit position the greedy choice is the largest joltage in the window that still leaves
  * enough batteries to fill the remaining positions; among equal joltages the earliest one wins
  * because it leaves the widest suffix. Returns None when the bank has fewer than `count`
  * batteries.
  */
def maxOrderedJoltage(bank: BatteryBank, count: Int): Option[Long] =
  val values = bank.joltages.map(Joltage.value)
  Option.unless(count <= 0 || count > values.length)(selectBest(values, count))

/** Greedily pick `count` digits from `values` in order, keeping the earliest of equal maxima. */
private def selectBest(values: Seq[Int], count: Int): Long =
  val (digits, _) = (0 until count).foldLeft((Seq.empty[Int], 0)) { case ((picked, start), pos) =>
    val lastAllowed = values.length - count + pos
    val (value, offset) = values.slice(start, lastAllowed + 1).zipWithIndex
      .maxBy((value, index) => (value, -index))
    (picked :+ value, start + offset + 1)
  }
  digits.foldLeft(0L)((number, digit) => number * 10 + digit)
end selectBest
