package aoc2026.day11

/** One instruction of the logistics software. */
enum Instruction:
  /** `acc = acc + amount`. */
  case Add(amount: Long, condition: Option[Condition])

  /** `acc = value - acc`. */
  case SubtractFrom(value: Long, condition: Option[Condition])
end Instruction
