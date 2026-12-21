package aoc2021.day01

/** Count how many measurements are larger than the immediately preceding measurement. */
def part1(input: Input): Int =
  val measurements = input.measurements
  measurements.zip(measurements.drop(1)).count { case (previous, current) =>
    depthValue(current) > depthValue(previous)
  }
