package aoc2019.day05

/** The TEST diagnostic program runs on the Intcode computer. Provide input 5 (thermal radiator
  * controller ID), run the diagnostic tests, and return the diagnostic code (the only output).
  */
def part2(input: Input): Int =
  val result = execute(input.program, Seq(5))
  result.outputs.last
