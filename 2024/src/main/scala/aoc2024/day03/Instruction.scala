package aoc2024.day03

/** A recognised uncorrupted instruction in the Day03 corrupted memory. */
enum Instruction:
  /** `mul(left, right)` multiplies two 1-3 digit numbers. */
  case Mul(left: Int, right: Int)

  /** `do()` re-enables subsequent multiplications. */
  case Enable

  /** `don't()` disables subsequent multiplications until the next `do()`. */
  case Disable
end Instruction
