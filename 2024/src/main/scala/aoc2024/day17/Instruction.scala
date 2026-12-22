package aoc2024.day17

/** A decoded 3-bit machine instruction together with its operand. */
enum Instruction:
  case Adv(operand: ComboOperand)
  case Bxl(literal: Int)
  case Bst(operand: ComboOperand)

  /** Jump to instruction index `target` (the literal token position divided by two). */
  case Jnz(target: Int)
  case Bxc
  case Out(operand: ComboOperand)
  case Bdv(operand: ComboOperand)
  case Cdv(operand: ComboOperand)
end Instruction
