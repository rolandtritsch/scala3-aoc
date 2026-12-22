package aoc2024.day14

/** The wrapped tile space the robots move through, measured in tiles. */
final case class Space(width: Long, height: Long)

/** The 101-by-103 tile space used by the official Day14 input. */
val DefaultSpace: Space = Space(101, 103)
