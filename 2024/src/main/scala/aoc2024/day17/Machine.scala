package aoc2024.day17

import scala.annotation.tailrec

import aoc2024.util.AocError

/** A complete Day17 machine: initial registers and program. */
final case class Machine(registers: Registers, program: Program)

/** Parse the debugger's register dump and comma-separated program. */
def parse(filename: String, input: String): Either[AocError, Machine] =
  val lines = input.linesIterator.toVector
  if lines.size != 5 then
    Left(AocError.ParseError(
      filename,
      s"expected 5 lines (three registers, a blank line, and the program), got ${lines.size}",
    ))
  else if lines(3).nonEmpty then
    Left(
      AocError.ParseError(filename, "line 4: expected a blank line between registers and program")
    )
  else
    for
      a <- parseRegister(filename, 1, lines(0), "Register A")
      b <- parseRegister(filename, 2, lines(1), "Register B")
      c <- parseRegister(filename, 3, lines(2), "Register C")
      program <- parseProgram(filename, 5, lines(4))
    yield Machine(Registers(a, b, c), program)
end parse

/** Parse one `Register X: <integer>` line, allowing only non-negative decimal values. */
private def parseRegister(
    filename: String,
    lineNumber: Int,
    line: String,
    label: String,
): Either[AocError, Long] =
  val prefix = s"$label: "
  if !line.startsWith(prefix) then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected '$label: <non-negative integer>'")
    )
  else
    val value = line.drop(prefix.length)
    if value.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: missing $label value"))
    else if value.exists(_.isWhitespace) then
      Left(AocError.ParseError(
        filename,
        s"line $lineNumber: unexpected whitespace at column ${prefix.length +
            value.indexWhere(_.isWhitespace) + 1}",
      ))
    else if !value.forall(_.isDigit) then
      Left(AocError.ParseError(
        filename,
        s"line $lineNumber: $label value must be a non-negative integer: $value",
      ))
    else
      value.toLongOption.toRight(
        AocError.ParseError(filename, s"line $lineNumber: $label value out of range: $value")
      )
end parseRegister

/** Parse the comma-separated program line into validated decoded instructions. */
private def parseProgram(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Program] =
  val prefix = "Program: "
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected 'Program: <comma-separated 3-bit numbers>'",
    ))
  else
    val body = line.drop(prefix.length)
    if body.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty program"))
    else
      val tokens = body.split(",", -1).toVector
      val parsed = tokens.zipWithIndex
        .foldLeft[Either[AocError, Vector[Int]]](Right(Vector.empty)) {
          case (acc, (token, index)) => acc.flatMap(values =>
              parseProgramValue(filename, lineNumber, index + 1, token).map(values :+ _)
            )
        }
      parsed.flatMap { values =>
        if values.size % 2 != 0 then
          Left(AocError.ParseError(
            filename,
            s"line $lineNumber: program has an odd number of values (${values.size})",
          ))
        else decodeProgram(filename, lineNumber, values)
      }
end parseProgram

/** Parse one program value as a 3-bit number in `[0, 7]`. */
private def parseProgramValue(
    filename: String,
    lineNumber: Int,
    position: Int,
    token: String,
): Either[AocError, Int] =
  if token.isEmpty then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: empty program value at position $position")
    )
  else if !token.forall(_.isDigit) then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: program value '$token' is not a 3-bit number at position $position",
    ))
  else
    token.toIntOption.filter(value => value >= 0 && value <= 7).toRight(AocError.ParseError(
      filename,
      s"line $lineNumber: program value out of range [0, 7]: $token",
    ))
end parseProgramValue

/** Decode validated opcode/operand pairs into instructions. */
private def decodeProgram(
    filename: String,
    lineNumber: Int,
    values: Vector[Int],
): Either[AocError, Program] = values.grouped(2).zipWithIndex
  .foldLeft[Either[AocError, Vector[Instruction]]](Right(Vector.empty)) {
    case (acc, (pair, index)) => acc.flatMap { instructions =>
        pair match
          case Seq(opcode, operand) =>
            decodeInstruction(filename, lineNumber, index, opcode, operand).map(instructions :+ _)
          case _ => Left(
              AocError
                .ParseError(filename, s"line $lineNumber: incomplete instruction at index $index")
            )
      }
  }.map(instructions => Program(instructions, values))
end decodeProgram

/** Decode one opcode and operand, applying the combo and jump-boundary rules. */
private def decodeInstruction(
    filename: String,
    lineNumber: Int,
    instructionIndex: Int,
    opcode: Int,
    operand: Int,
): Either[AocError, Instruction] = opcode match
  case 0 => parseCombo(filename, lineNumber, instructionIndex, operand).map(Instruction.Adv.apply)
  case 1 => Right(Instruction.Bxl(operand))
  case 2 => parseCombo(filename, lineNumber, instructionIndex, operand).map(Instruction.Bst.apply)
  case 3 =>
    if operand % 2 != 0 then
      Left(AocError.ParseError(
        filename,
        s"line $lineNumber: instruction $instructionIndex: jump target $operand is not an instruction boundary",
      ))
    else Right(Instruction.Jnz(operand / 2))
  case 4 => Right(Instruction.Bxc)
  case 5 => parseCombo(filename, lineNumber, instructionIndex, operand).map(Instruction.Out.apply)
  case 6 => parseCombo(filename, lineNumber, instructionIndex, operand).map(Instruction.Bdv.apply)
  case 7 => parseCombo(filename, lineNumber, instructionIndex, operand).map(Instruction.Cdv.apply)
  case other => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: instruction $instructionIndex: invalid opcode $other",
    ))
end decodeInstruction

/** Decode a combo operand, rejecting the reserved value 7. */
private def parseCombo(
    filename: String,
    lineNumber: Int,
    instructionIndex: Int,
    operand: Int,
): Either[AocError, ComboOperand] = operand match
  case 0 => Right(ComboOperand.Literal(0))
  case 1 => Right(ComboOperand.Literal(1))
  case 2 => Right(ComboOperand.Literal(2))
  case 3 => Right(ComboOperand.Literal(3))
  case 4 => Right(ComboOperand.RegisterA)
  case 5 => Right(ComboOperand.RegisterB)
  case 6 => Right(ComboOperand.RegisterC)
  case 7 => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: instruction $instructionIndex: combo operand 7 is reserved",
    ))
  case other => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: instruction $instructionIndex: invalid combo operand $other",
    ))
end parseCombo

/** Execute the machine until it halts, returning the values emitted by `out` instructions. */
def run(machine: Machine): Seq[Int] =
  executeFrom(machine.registers, machine.program.instructions, 0, Vector.empty)

/** Run instructions from `pointer` (an instruction index), collecting emitted values. */
@tailrec
private def executeFrom(
    registers: Registers,
    instructions: Vector[Instruction],
    pointer: Int,
    output: Vector[Int],
): Vector[Int] =
  if pointer < 0 || pointer >= instructions.size then output
  else
    instructions(pointer) match
      case Instruction.Adv(operand) => executeFrom(
          registers.copy(a = divideByPowerOfTwo(registers.a, comboValue(registers, operand))),
          instructions,
          pointer + 1,
          output,
        )
      case Instruction.Bxl(literal) => executeFrom(
          registers.copy(b = registers.b ^ literal.toLong),
          instructions,
          pointer + 1,
          output,
        )
      case Instruction.Bst(operand) => executeFrom(
          registers.copy(b = comboValue(registers, operand) % 8L),
          instructions,
          pointer + 1,
          output,
        )
      case Instruction.Jnz(target) =>
        val next = if registers.a == 0 then pointer + 1 else target
        executeFrom(registers, instructions, next, output)
      case Instruction.Bxc => executeFrom(
          registers.copy(b = registers.b ^ registers.c),
          instructions,
          pointer + 1,
          output,
        )
      case Instruction.Out(operand) =>
        val value = (comboValue(registers, operand) % 8L).toInt
        executeFrom(registers, instructions, pointer + 1, output :+ value)
      case Instruction.Bdv(operand) => executeFrom(
          registers.copy(b = divideByPowerOfTwo(registers.a, comboValue(registers, operand))),
          instructions,
          pointer + 1,
          output,
        )
      case Instruction.Cdv(operand) => executeFrom(
          registers.copy(c = divideByPowerOfTwo(registers.a, comboValue(registers, operand))),
          instructions,
          pointer + 1,
          output,
        )
end executeFrom

/** Evaluate a combo operand against the current register values. */
private def comboValue(registers: Registers, operand: ComboOperand): Long = operand match
  case ComboOperand.Literal(value) => value.toLong
  case ComboOperand.RegisterA      => registers.a
  case ComboOperand.RegisterB      => registers.b
  case ComboOperand.RegisterC      => registers.c

/** Divide a non-negative register by 2^exponent, truncating to an integer. */
private def divideByPowerOfTwo(value: Long, exponent: Long): Long =
  if exponent >= 63L then 0L else value / (1L << exponent.toInt)
