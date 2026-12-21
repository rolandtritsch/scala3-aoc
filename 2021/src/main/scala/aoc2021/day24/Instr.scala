package aoc2021.day24

/** One ALU instruction. `Input` is the only instruction without an operand: it consumes the next
  * digit of the model number.
  */
enum Instr:
  case Input(target: Reg)
  case Add(target: Reg, operand: Operand)
  case Mul(target: Reg, operand: Operand)
  case Div(target: Reg, operand: Operand)
  case Mod(target: Reg, operand: Operand)
  case Eql(target: Reg, operand: Operand)
end Instr
