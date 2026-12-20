package aoc2020.day23

/** A cup label, unique within the starting circle. */
opaque type Cup = Int

private[day23] def cup(label: Int): Cup = label

private[day23] def cupLabel(value: Cup): Int = value
