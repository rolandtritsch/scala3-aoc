package aoc2022.day06

private val startOfMessageLength = 14

/** Report the processed-character count at the end of the first all-distinct start-of-message
  * marker.
  */
def part2(input: Input): Option[Int] = firstMarkerEnd(input.stream, startOfMessageLength)
