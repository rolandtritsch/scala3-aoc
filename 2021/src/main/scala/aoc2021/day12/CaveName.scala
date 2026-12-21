package aoc2021.day12

/** A validated cave name: non-empty ASCII letters with consistent case. */
opaque type CaveName = String

private[day12] def caveName(value: String): CaveName = value
