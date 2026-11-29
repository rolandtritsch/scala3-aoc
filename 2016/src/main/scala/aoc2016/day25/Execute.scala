package aoc2016.day25

import scala.annotation.tailrec

/** Run assembunny instructions to completion, collecting every `out` value in order.
  *
  * The program halts when the program counter leaves the instruction range. Used by tests to
  * compare against the clock search; [[step]] is shared with the part 1 search.
  */
def execute(instructions: Seq[Instruction], initial: Registers = Registers(0, 0, 0, 0)): Seq[Int] =
  @tailrec
  def loop(
      programCounter: Int,
      program: Vector[Instruction],
      registers: Registers,
      outputs: Vector[Int],
  ): Seq[Int] = program.lift(programCounter) match
    case None              => outputs
    case Some(instruction) =>
      val (nextCounter, nextRegisters, output) =
        step(instruction, programCounter, program, registers)
      loop(nextCounter, program, nextRegisters, output.fold(outputs)(outputs :+ _))
  end loop

  loop(0, instructions.toVector, initial, Vector.empty)
end execute

/** Advance one instruction, returning the next program counter, registers, and any transmitted
  * value. `out` yields `Some(value)`; every other instruction yields `None`.
  */
def step(
    instruction: Instruction,
    programCounter: Int,
    program: Vector[Instruction],
    registers: Registers,
): (Int, Registers, Option[Int]) = instruction match
  case Instruction.Copy(source, target) =>
    (programCounter + 1, update(registers, target, read(registers, source)), None)
  case Instruction.Increment(register) =>
    (programCounter + 1, update(registers, register, read(registers, register) + 1), None)
  case Instruction.Decrement(register) =>
    (programCounter + 1, update(registers, register, read(registers, register) - 1), None)
  case Instruction.JumpNotZero(source, offset) =>
    val nextCounter =
      if read(registers, source) != 0 then programCounter + read(registers, offset)
      else programCounter + 1
    (nextCounter, registers, None)
  case Instruction.Out(source) => (programCounter + 1, registers, Some(read(registers, source)))
end step

def read(registers: Registers, source: Value): Int = source match
  case Value.Literal(number)         => number
  case Value.RegisterValue(register) => read(registers, register)

def read(registers: Registers, register: Register): Int = register match
  case Register.A => registers.a
  case Register.B => registers.b
  case Register.C => registers.c
  case Register.D => registers.d

def update(registers: Registers, register: Register, value: Int): Registers = register match
  case Register.A => registers.copy(a = value)
  case Register.B => registers.copy(b = value)
  case Register.C => registers.copy(c = value)
  case Register.D => registers.copy(d = value)
