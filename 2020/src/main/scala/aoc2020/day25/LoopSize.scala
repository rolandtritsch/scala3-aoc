package aoc2020.day25

/** How many transform steps a device applies to its subject number. */
opaque type LoopSize = Int

private[day25] def loopSize(value: Int): LoopSize = value

private[day25] def loopSizeValue(size: LoopSize): Int = size
