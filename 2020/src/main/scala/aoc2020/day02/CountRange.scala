package aoc2020.day02

/** Inclusive bounds on how many times a policy's letter must occur in its password. */
opaque type CountRange = (Int, Int)

private[day02] def countRange(minimum: Int, maximum: Int): CountRange = (minimum, maximum)

private[day02] def countRangeBounds(range: CountRange): (Int, Int) = range
