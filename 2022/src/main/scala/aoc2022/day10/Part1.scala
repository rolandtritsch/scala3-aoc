package aoc2022.day10

/** Cycles at which the signal strength is sampled: 20, then every 40 cycles through 220. */
private val sampledCycles: Seq[Int] = (20 to 220 by 40).toSeq

/** Sum the signal strength (cycle number times X) at the six sampled cycles. */
def part1(input: Input): Int = cycleXValues(input.instructions).zipWithIndex
  .collect { case (x, index) if sampledCycles.contains(index + 1) => (index + 1) * x }.sum
