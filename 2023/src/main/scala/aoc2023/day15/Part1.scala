package aoc2023.day15

/** Sum of the HASH value of every step in the initialization sequence. */
def part1(steps: Seq[Step]): Int = steps.map(step => hash(stepText(step))).sum
