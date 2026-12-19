package aoc2019.day07

import aoc2019.day05.execute

/** Find the highest signal that can be sent to the thrusters by trying every possible permutation of
  * phase settings (0-4) on the five amplifiers connected in series.
  */
def part1(input: Input): Int =
  val program = input.program

  (0 to 4).permutations.map { phases =>
    val signalA = execute(program, Seq(phases(0), 0)).outputs.last
    val signalB = execute(program, Seq(phases(1), signalA)).outputs.last
    val signalC = execute(program, Seq(phases(2), signalB)).outputs.last
    val signalD = execute(program, Seq(phases(3), signalC)).outputs.last
    execute(program, Seq(phases(4), signalD)).outputs.last
  }.max
end part1
