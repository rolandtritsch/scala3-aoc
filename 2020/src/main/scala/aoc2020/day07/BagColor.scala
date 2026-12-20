package aoc2020.day07

/** A bag color, as it appears before "bags contain" and inside content lists. */
opaque type BagColor = String

private[day07] def bagColor(value: String): BagColor = value

private[day07] def bagColorValue(value: BagColor): String = value
