package aoc2019.day05

import scala.annotation.tailrec

/** The complete memory of an Intcode computer: a sequence of integer values. */
opaque type Memory = Vector[Int]

object Memory:
  def apply(values: Int*): Memory = values.toVector

  extension (memory: Memory)
    def value: Vector[Int] = memory
    def apply(pos: Int): Int = memory(pos)
    def updated(pos: Int, value: Int): Memory = memory.updated(pos, value)

end Memory

/** An Intcode program and its input values. */
final case class Program(memory: Memory, inputs: Seq[Int])

/** The result of executing an Intcode program: the modified memory and all output values. */
final case class Result(memory: Memory, outputs: Seq[Int])

/** Extract the mode of a parameter from the instruction value. */
private def paramMode(instruction: Int, paramIndex: Int): Int = instruction match
  case _ if paramIndex == 0 => (instruction / 100) % 10
  case _ if paramIndex == 1 => (instruction / 1000) % 10
  case _ if paramIndex == 2 => (instruction / 10000) % 10

/** Read the value of a parameter, accounting for its mode. */
private def readParam(memory: Memory, pc: Int, instruction: Int, paramIndex: Int): Int =
  val mode = paramMode(instruction, paramIndex)
  val value = memory(pc + paramIndex + 1)
  if mode == 0 then memory(value) else value

/** Get the position to write to — always uses position mode for write targets. */
private def writePos(memory: Memory, pc: Int, paramIndex: Int): Int = memory(pc + paramIndex + 1)

/** Execute an Intcode program, returning the final memory and all output values. */
def execute(program: Memory, inputs: Seq[Int]): Result =
  @tailrec
  def loop(memory: Memory, pc: Int, remainingInputs: Seq[Int], outputs: List[Int]): Result =
    val instruction = memory(pc)
    val opcode = instruction % 100

    opcode match
      case 1 => // add
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val p3 = writePos(memory, pc, 2)
        loop(memory.updated(p3, p1 + p2), pc + 4, remainingInputs, outputs)

      case 2 => // multiply
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val p3 = writePos(memory, pc, 2)
        loop(memory.updated(p3, p1 * p2), pc + 4, remainingInputs, outputs)

      case 3 => // input
        val p1 = writePos(memory, pc, 0)
        val input = remainingInputs.head
        loop(memory.updated(p1, input), pc + 2, remainingInputs.tail, outputs)

      case 4 => // output
        val p1 = readParam(memory, pc, instruction, 0)
        loop(memory, pc + 2, remainingInputs, outputs :+ p1)

      case 5 => // jump-if-true
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val nextPc = if p1 != 0 then p2 else pc + 3
        loop(memory, nextPc, remainingInputs, outputs)

      case 6 => // jump-if-false
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val nextPc = if p1 == 0 then p2 else pc + 3
        loop(memory, nextPc, remainingInputs, outputs)

      case 7 => // less than
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val p3 = writePos(memory, pc, 2)
        loop(memory.updated(p3, if p1 < p2 then 1 else 0), pc + 4, remainingInputs, outputs)

      case 8 => // equals
        val p1 = readParam(memory, pc, instruction, 0)
        val p2 = readParam(memory, pc, instruction, 1)
        val p3 = writePos(memory, pc, 2)
        loop(memory.updated(p3, if p1 == p2 then 1 else 0), pc + 4, remainingInputs, outputs)

      case 99 => Result(memory, outputs)
      case _  => Result(memory, outputs) // halt on unknown opcode

  end loop

  loop(program, 0, inputs, List.empty)
end execute
