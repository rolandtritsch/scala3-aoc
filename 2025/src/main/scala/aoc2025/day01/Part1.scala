package aoc2025.day01

/** Number of rotations that leave the dial pointing at 0. */
def part1(rotations: Seq[Rotation]): Long = rotations.scanLeft(50)(rotate).drop(1).count(_ == 0)
  .toLong
