package aoc2021.day24

/** The right-hand side of an ALU instruction: either a register or a literal integer. */
enum Operand:
  case Variable(reg: Reg)
  case Literal(value: Long)
end Operand
