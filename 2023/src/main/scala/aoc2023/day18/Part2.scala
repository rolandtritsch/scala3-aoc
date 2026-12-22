package aoc2023.day18

/** Cubic metres of lava the lagoon holds when every step follows its colour's encoded dig. */
def part2(steps: Seq[Step]): Long = lagoonVolume(steps.map(_.encoded))
