package aoc2022.day10

/** One CPU instruction: a one-cycle no-op or a two-cycle addition to register X. */
enum Instruction:
  case Noop
  case Addx(value: Int)
end Instruction
