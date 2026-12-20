package aoc2020.day09

/** A non-negative number transmitted in the XMAS data stream. */
opaque type XmasNumber = Long

private[day09] def xmasNumber(value: Long): XmasNumber = value

private[day09] def xmasNumberValue(number: XmasNumber): Long = number
