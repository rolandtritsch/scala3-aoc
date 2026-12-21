package aoc2021.day24

import aoc2021.util.AocError

/** Run one block on `digit`, starting from `state`. */
def runBlock(block: Block, state: State[Long], digit: Long): Either[AocError, State[Long]] = block
  .instructions.foldLeft[Either[AocError, State[Long]]](Right(state)) { (result, instr) =>
    result.flatMap(current => runInstr(instr, current, digit))
  }

/** Run a whole program on a model number, feeding one digit to each block. */
def runProgram(program: Program, digits: Seq[Long]): Either[AocError, State[Long]] =
  if digits.length != program.blocks.length then
    Left(
      AocError.ValidationError(s"expected ${program.blocks.length} digits, found ${digits.length}")
    )
  else
    program.blocks.zip(digits)
      .foldLeft[Either[AocError, State[Long]]](Right(State(0L, 0L, 0L, 0L))) {
        case (result, (block, digit)) => result.flatMap(state => runBlock(block, state, digit))
      }
end runProgram

/** The current value of an operand, whether it names a register or a literal. */
def operandValue(state: State[Long], operand: Operand): Long = operand match
  case Operand.Variable(reg)  => state.read(reg)
  case Operand.Literal(value) => value

private def runInstr(instr: Instr, state: State[Long], digit: Long): Either[AocError, State[Long]] =
  instr match
    case Instr.Input(target)        => Right(state.write(target, digit))
    case Instr.Add(target, operand) =>
      Right(state.write(target, state.read(target) + operandValue(state, operand)))
    case Instr.Mul(target, operand) =>
      Right(state.write(target, state.read(target) * operandValue(state, operand)))
    case Instr.Div(target, operand) => divide(state.read(target), operandValue(state, operand))
        .map(value => state.write(target, value))
    case Instr.Mod(target, operand) => modulo(state.read(target), operandValue(state, operand))
        .map(value => state.write(target, value))
    case Instr.Eql(target, operand) =>
      val equal = state.read(target) == operandValue(state, operand)
      Right(state.write(target, if equal then 1L else 0L))
end runInstr

/** Truncating division, as the ALU performs it: round the quotient toward zero. */
private def divide(dividend: Long, divisor: Long): Either[AocError, Long] =
  if divisor == 0 then Left(AocError.ValidationError("div with a zero divisor is not allowed"))
  else Right(dividend / divisor)

/** The remainder after a truncating division; the puzzle defines `mod` only for a non-negative
  * dividend and a positive divisor.
  */
private def modulo(dividend: Long, divisor: Long): Either[AocError, Long] =
  if divisor <= 0 then Left(AocError.ValidationError(s"mod with divisor $divisor is not allowed"))
  else if dividend < 0 then
    Left(AocError.ValidationError(s"mod with negative dividend $dividend is not allowed"))
  else Right(dividend % divisor)
