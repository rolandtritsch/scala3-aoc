package aoc2023.day18

/** Cubic metres of lava the lagoon holds when dug following every step's direction and distance. */
def part1(steps: Seq[Step]): Long =
  lagoonVolume(steps.map(step => Dig(step.direction, step.distance)))
