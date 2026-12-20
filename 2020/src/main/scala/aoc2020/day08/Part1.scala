package aoc2020.day08

/** Run the boot code until an instruction repeats or execution leaves the program. */
def part1(input: Input): Int = run(input.instructions) match
  case Outcome.Terminated(accumulator) => accumulator
  case Outcome.Looped(accumulator)     => accumulator
