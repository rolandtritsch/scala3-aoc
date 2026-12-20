package aoc2020.day09

/** Preamble length of the full puzzle input: the 25 numbers before the first checked number. */
private val preambleLength = 25

/** Find the first number after the preamble that is not the sum of two different numbers in the 25
  * numbers before it; `None` when every number follows the rule.
  */
def part1(input: Input): Option[XmasNumber] = firstInvalid(input.numbers, preambleLength)

/** Find the first number that has no two different values in the preceding `preambleLength` numbers
  * summing to it; `None` when every number after the preamble is valid.
  */
def firstInvalid(numbers: Seq[XmasNumber], preambleLength: Int): Option[XmasNumber] =
  val values = numbers.map(xmasNumberValue)
  // `collectFirst` stops at the first invalid number instead of scanning the rest of the stream.
  values.zipWithIndex.collectFirst {
    case (value, index)
      if index >= preambleLength &&
        !isPairSum(value, values.slice(index - preambleLength, index)) => xmasNumber(value)
  }
end firstInvalid

/** True when two numbers with different values in `window` sum to `value`. */
private def isPairSum(value: Long, window: Seq[Long]): Boolean =
  val candidates = window.toSet
  window.exists { number =>
    val other = value - number
    other != number && candidates.contains(other)
  }
end isPairSum
