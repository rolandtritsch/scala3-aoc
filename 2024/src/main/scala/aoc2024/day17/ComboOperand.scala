package aoc2024.day17

/** A combo operand: a literal 0-3 or one of the machine's registers. */
enum ComboOperand:
  case Literal(value: Int)
  case RegisterA
  case RegisterB
  case RegisterC
end ComboOperand
