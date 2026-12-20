package aoc2019.day09

/** Run the BOOST program in sensor boost mode (input = 2). The program uses all opcodes and
  * parameter modes to compute the coordinates of the distress signal.
  */
def part2(input: Input): Long =
  val result = execute(input.program, Seq(2L))
  result.outputs.last
