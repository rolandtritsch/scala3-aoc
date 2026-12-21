package aoc2022.day06

private val startOfPacketLength = 4

/** Report the processed-character count at the end of the first all-distinct start-of-packet
  * marker.
  */
def part1(input: Input): Option[Int] = firstMarkerEnd(input.stream, startOfPacketLength)
