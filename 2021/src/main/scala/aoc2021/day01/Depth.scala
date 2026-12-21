package aoc2021.day01

/** A single sea-floor depth measurement. */
opaque type Depth = Int

private[day01] def depthValue(depth: Depth): Int = depth

/** Parse a depth token, accepting only an integer value. */
private[day01] def parseDepth(text: String): Option[Depth] = text.toIntOption
