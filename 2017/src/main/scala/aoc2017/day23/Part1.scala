package aoc2017.day23

import scala.annotation.tailrec
import scala.collection.mutable

/** The number of times the `mul` instruction is executed while the program runs to completion in
  * debug mode.
  *
  * Registers start at zero and each holds one integer. Execution follows the program counter until
  * it moves outside the instruction range; each `mul` increments the returned counter. Registers
  * are held as [[Long]] so `mul` never overflows before a later `sub` reduces the result; jump
  * offsets are always small integers.
  */
def part1(input: Input): Long =
  val registers = mutable.Map.empty[Char, Long].withDefaultValue(0L)

  def eval(value: Value): Long = value match
    case Value.Register(name) => registers(name)
    case Value.Literal(n)     => n

  @tailrec
  def run(pc: Int, mulCount: Long): Long =
    if pc < 0 || pc >= input.instructions.size then mulCount
    else
      input.instructions(pc) match
        case Instruction.Set(target, value) =>
          registers(target) = eval(value)
          run(pc + 1, mulCount)
        case Instruction.Sub(target, value) =>
          registers(target) = registers(target) - eval(value)
          run(pc + 1, mulCount)
        case Instruction.Mul(target, value) =>
          registers(target) = registers(target) * eval(value)
          run(pc + 1, mulCount + 1)
        case Instruction.Jnz(test, offset) =>
          if eval(test) != 0 then run(pc + eval(offset).toInt, mulCount) else run(pc + 1, mulCount)
  end run

  run(0, 0L)
end part1
