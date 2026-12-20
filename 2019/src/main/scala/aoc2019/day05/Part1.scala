package aoc2019.day05

/** The TEST diagnostic program runs on the Intcode computer. Provide input 1 (air conditioner unit
  * ID), run the diagnostic tests, and return the diagnostic code (the last output value).
  */
def part1(input: Input): Int =
  val result = execute(input.program, Seq(1))
  result.outputs.last
