package aoc2016.day23

enum Instruction:
  case Copy(source: Value, target: Register)
  case Increment(register: Register)
  case Decrement(register: Register)
  case JumpNotZero(source: Value, offset: Value)
  case Toggle(source: Value)

  /** A toggled instruction whose operands no longer form a valid instruction.
    *
    * The puzzle rules require such an instruction to be skipped when reached, so it is a distinct
    * program state rather than a parse failure.
    */
  case Invalid

/** Apply the Day 23 `tgl` toggle to a single instruction.
  *
  * One-argument instructions flip between `inc` and `dec`, except `tgl`, which becomes `inc`.
  * Two-argument instructions flip between `cpy` and `jnz`. Operands are preserved unchanged. When
  * the flipped operands are not a legal instruction (for example a `cpy` whose target is a
  * literal), the result is [[Instruction.Invalid]] and is skipped if it is later executed.
  */
def toggle(instruction: Instruction): Instruction = instruction match
  case Instruction.Copy(source, target) => Instruction
      .JumpNotZero(source, Value.RegisterValue(target))
  case Instruction.JumpNotZero(source, Value.RegisterValue(target)) => Instruction
      .Copy(source, target)
  case Instruction.JumpNotZero(_, Value.Literal(_))      => Instruction.Invalid
  case Instruction.Increment(register)                   => Instruction.Decrement(register)
  case Instruction.Decrement(register)                   => Instruction.Increment(register)
  case Instruction.Toggle(Value.RegisterValue(register)) => Instruction.Increment(register)
  case Instruction.Toggle(Value.Literal(_))              => Instruction.Invalid
  case Instruction.Invalid                               => Instruction.Invalid
end toggle
