package aoc2019.day09

/** Run the BOOST program in test mode (input = 1). The program checks every opcode and parameter
  * mode, and reports no malfunctioning opcodes. It outputs a single value: the BOOST keycode.
  */
def part1(input: Input): Long =
  val result = execute(input.program, Seq(1L))
  result.outputs.last
