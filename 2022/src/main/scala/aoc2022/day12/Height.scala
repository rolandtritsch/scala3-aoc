package aoc2022.day12

/** Elevation of a grid square: 0 for 'a' through 25 for 'z'. */
final case class Height(value: Int)

/** True when the destination is at most one level higher than the current square. */
def canStepTo(from: Height, to: Height): Boolean = to.value <= from.value + 1
