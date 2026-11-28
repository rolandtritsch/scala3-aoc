package aoc2016.day23

import scala.annotation.tailrec

/** A `jnz`-terminated two-instruction countdown loop.
  *
  * The loop body is `first; second; jnz counter -2`, where `first` and `second` are an increment
  * and a decrement (in either order) on `target` and `counter`. Each iteration moves one unit from
  * `counter` to `target`, so the whole loop adds the starting `counter` to `target` and leaves
  * `counter` at zero. Collapsing it to that net effect keeps part 2 fast without changing any other
  * instruction or `tgl` state.
  */
private final case class Countdown(target: Register, counter: Register, targetFirst: Boolean)

/** The two compound blocks whose nested countdown loops dominate the program.
  *
  * Block A (`cpy a d; cpy 0 a; cpy b c; <countdown c into a>; dec d; jnz d -5`) multiplies the
  * original `a` by `b` into `a`. Block B (`dec b; cpy b c; cpy c d; <countdown d into c>`)
  * decrements `b` and doubles it into `c`. Each block is collapsed only when every instruction is
  * still intact, so `tgl` mutations that alter a block disable the shortcut and the faithful step
  * handles it.
  */
private final case class Block(instructions: Seq[Instruction], apply: Registers => Registers)

/** The countdown loops present in the Day 23 program, in the order they can appear. */
private val Countdowns: Seq[Countdown] = Seq(
  Countdown(Register.A, Register.C, targetFirst = true),
  Countdown(Register.C, Register.D, targetFirst = false),
  Countdown(Register.A, Register.D, targetFirst = true),
)

private val Blocks: Seq[Block] = Seq(
  Block(
    Seq(
      Instruction.Copy(Value.RegisterValue(Register.A), Register.D),
      Instruction.Copy(Value.Literal(0), Register.A),
      Instruction.Copy(Value.RegisterValue(Register.B), Register.C),
      Instruction.Increment(Register.A),
      Instruction.Decrement(Register.C),
      Instruction.JumpNotZero(Value.RegisterValue(Register.C), Value.Literal(-2)),
      Instruction.Decrement(Register.D),
      Instruction.JumpNotZero(Value.RegisterValue(Register.D), Value.Literal(-5)),
    ),
    registers => registers.copy(a = registers.b * registers.a, c = 0, d = 0),
  ),
  Block(
    Seq(
      Instruction.Decrement(Register.B),
      Instruction.Copy(Value.RegisterValue(Register.B), Register.C),
      Instruction.Copy(Value.RegisterValue(Register.C), Register.D),
      Instruction.Decrement(Register.D),
      Instruction.Increment(Register.C),
      Instruction.JumpNotZero(Value.RegisterValue(Register.D), Value.Literal(-2)),
    ),
    registers =>
      val decremented = registers.b - 1
      registers.copy(b = decremented, c = 2 * decremented, d = 0),
  ),
)

private def countdownBody(countdown: Countdown): Seq[Instruction] =
  val Countdown(target, counter, targetFirst) = countdown
  val incrementTarget = Instruction.Increment(target)
  val decrementCounter = Instruction.Decrement(counter)
  val body =
    if targetFirst then Seq(incrementTarget, decrementCounter)
    else Seq(decrementCounter, incrementTarget)
  body :+ Instruction.JumpNotZero(Value.RegisterValue(counter), Value.Literal(-2))
end countdownBody

private def blockAt(program: Seq[Instruction], programCounter: Int): Option[Block] = Blocks
  .find { block =>
    block.instructions.indices
      .forall(i => program.lift(programCounter + i).contains(block.instructions(i)))
  }

private def loopAt(program: Seq[Instruction], programCounter: Int): Option[Countdown] = Countdowns
  .find { countdown =>
    val body = countdownBody(countdown)
    body.indices.forall(i => program.lift(programCounter + i).contains(body(i)))
  }

def part2(instructions: Seq[Instruction]): Int =
  executeCollapsed(instructions, Registers(a = 12, b = 0, c = 0, d = 0)).a

/** Execute assembunny instructions, collapsing the compound blocks and countdown loops.
  *
  * Every instruction outside a recognised block or countdown advances exactly as in [[execute]], so
  * `tgl` mutations and jumps behave identically; only the hot loops are shortcut.
  */
private def executeCollapsed(instructions: Seq[Instruction], initial: Registers): Registers =
  @tailrec
  def loop(programCounter: Int, program: Vector[Instruction], registers: Registers): Registers =
    program.lift(programCounter) match
      case None    => registers
      case Some(_) => blockAt(program, programCounter) match
          case Some(block) =>
            loop(programCounter + block.instructions.size, program, block.apply(registers))
          case None => loopAt(program, programCounter) match
              case Some(countdown) =>
                loop(programCounter + 3, program, collapse(countdown, registers))
              case None =>
                val (nextCounter, nextProgram, nextRegisters) =
                  step(program(programCounter), programCounter, program, registers)
                loop(nextCounter, nextProgram, nextRegisters)
  end loop

  loop(0, instructions.toVector, initial)
end executeCollapsed

private def collapse(countdown: Countdown, registers: Registers): Registers =
  val Countdown(target, counter, _) = countdown
  val amount = readCounter(registers, counter)
  val updated = writeCounter(registers, target, readCounter(registers, target) + amount)
  writeCounter(updated, counter, 0)

private def readCounter(registers: Registers, register: Register): Int = register match
  case Register.A => registers.a
  case Register.B => registers.b
  case Register.C => registers.c
  case Register.D => registers.d

private def writeCounter(registers: Registers, register: Register, value: Int): Registers =
  register match
    case Register.A => registers.copy(a = value)
    case Register.B => registers.copy(b = value)
    case Register.C => registers.copy(c = value)
    case Register.D => registers.copy(d = value)
end writeCounter
