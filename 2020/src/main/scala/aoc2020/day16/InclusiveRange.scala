package aoc2020.day16

/** An inclusive numeric range declared for one ticket field. */
final case class InclusiveRange(low: Int, high: Int)

/** Whether a value lies within the inclusive range. */
def includes(range: InclusiveRange, value: Int): Boolean = value >= range.low && value <= range.high
