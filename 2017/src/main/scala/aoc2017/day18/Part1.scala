package aoc2017.day18

import scala.annotation.tailrec
import scala.collection.mutable

/** The frequency recovered by the first `rcv` executed with a non-zero operand.
  *
  * Registers start at zero and each holds one integer. A `snd` records the value played, and the
  * answer is that value at the first non-zero `rcv`. Registers are held as [[Long]] so `mul` never
  * overflows before a subsequent `mod` reduces the result; jump offsets are always small integers.
  */
def part1(input: Input): Long =
  val registers = mutable.Map.empty[Char, Long].withDefaultValue(0L)

  def eval(value: Value): Long = value match
    case Value.Register(name) => registers(name)
    case Value.Literal(n)     => n

  @tailrec
  def run(pc: Int, lastPlayed: Long): Long =
    if pc < 0 || pc >= input.instructions.size then lastPlayed
    else
      input.instructions(pc) match
        case Instruction.Snd(value)         => run(pc + 1, eval(value))
        case Instruction.Set(target, value) =>
          registers(target) = eval(value)
          run(pc + 1, lastPlayed)
        case Instruction.Add(target, value) =>
          registers(target) = registers(target) + eval(value)
          run(pc + 1, lastPlayed)
        case Instruction.Mul(target, value) =>
          registers(target) = registers(target) * eval(value)
          run(pc + 1, lastPlayed)
        case Instruction.Mod(target, value) =>
          registers(target) = registers(target) % eval(value)
          run(pc + 1, lastPlayed)
        case Instruction.Rcv(value) =>
          if eval(value) != 0 then lastPlayed else run(pc + 1, lastPlayed)
        case Instruction.Jgz(test, offset) =>
          if eval(test) > 0 then run(pc + eval(offset).toInt, lastPlayed)
          else run(pc + 1, lastPlayed)
  end run

  run(0, 0L)
end part1
