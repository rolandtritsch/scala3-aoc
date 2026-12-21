package aoc2021.day01

/** Count how many three-measurement sliding-window sums are larger than the previous sum. */
def part2(input: Input): Int =
  val measurements = input.measurements.map(depthValue)
  val windowSums = measurements.sliding(3).collect { case Seq(first, second, third) =>
    first + second + third
  }.toSeq
  countIncreases(windowSums)
end part2
