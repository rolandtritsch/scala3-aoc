package aoc2019.day19

import scala.annotation.tailrec

/** The complete memory of an Intcode computer: a vector of Long values, auto-expanding with zeros
  * when read or written beyond the initial allocation. Negative addresses are invalid and will
  * produce an IndexOutOfBoundsException from the underlying Vector.
  */
final case class Memory private (private val data: Vector[Long]):

  /** Read a memory address, returning 0 for any uninitialized address beyond the current bounds. */
  def apply(pos: Int): Long = if pos >= 0 && pos < data.length then data(pos) else 0L

  /** Write a value to a memory address, auto-expanding the vector with zeros as needed. */
  def updated(pos: Int, value: Long): Memory =
    if pos >= 0 && pos < data.length then Memory(data.updated(pos, value))
    else Memory(data.padTo(pos + 1, 0L).updated(pos, value))

end Memory

object Memory:
  def apply(values: Long*): Memory = Memory(values.toVector)
  def fromVector(values: Vector[Long]): Memory = Memory(values)
end Memory

/** An Intcode program and its input values. */
final case class Program(memory: Memory, inputs: Seq[Long])

/** The result of executing an Intcode program: the modified memory and all output values. */
final case class Result(memory: Memory, outputs: Seq[Long])

/** Extract the mode of a parameter from the instruction value. */
private def paramMode(instruction: Long, paramIndex: Int): Long = instruction match
  case _ if paramIndex == 0 => (instruction / 100) % 10
  case _ if paramIndex == 1 => (instruction / 1000) % 10
  case _ if paramIndex == 2 => (instruction / 10000) % 10

/** Read the value of a parameter, accounting for its mode. Mode 0 = position, 1 = immediate, 2 =
  * relative (relativeBase + parameter).
  */
private def readParam(
    memory: Memory,
    pc: Int,
    instruction: Long,
    paramIndex: Int,
    relativeBase: Int,
): Long =
  val mode = paramMode(instruction, paramIndex).toInt
  val value = memory(pc + paramIndex + 1)
  mode match
    case 0 => memory(value.toInt)
    case 1 => value
    case 2 => memory(relativeBase + value.toInt)
end readParam

/** Get the write position, applying position or relative mode (immediate mode is not valid for
  * write targets).
  */
private def writePos(
    memory: Memory,
    pc: Int,
    instruction: Long,
    paramIndex: Int,
    relativeBase: Int,
): Int =
  val mode = paramMode(instruction, paramIndex).toInt
  val value = memory(pc + paramIndex + 1)
  mode match
    case 0 => value.toInt
    case 2 => relativeBase + value.toInt
    case _ => value.toInt // immediate mode for a write target is undefined, treat as position
end writePos

/** Execute an Intcode program, returning the final memory and all output values. The program runs
  * with full support for position, immediate, and relative parameter modes, plus opcode 9 for
  * adjusting the relative base.
  */
def execute(program: Memory, inputs: Seq[Long]): Result =
  @tailrec
  def loop(
      memory: Memory,
      pc: Int,
      remainingInputs: Seq[Long],
      outputs: List[Long],
      relativeBase: Int,
  ): Result =
    val instruction = memory(pc)
    val opcode = (instruction % 100).toInt

    opcode match
      case 1 => // add
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val p3 = writePos(memory, pc, instruction, 2, relativeBase)
        loop(memory.updated(p3, p1 + p2), pc + 4, remainingInputs, outputs, relativeBase)

      case 2 => // multiply
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val p3 = writePos(memory, pc, instruction, 2, relativeBase)
        loop(memory.updated(p3, p1 * p2), pc + 4, remainingInputs, outputs, relativeBase)

      case 3 => // input
        val p1 = writePos(memory, pc, instruction, 0, relativeBase)
        val input = remainingInputs.head
        loop(memory.updated(p1, input), pc + 2, remainingInputs.tail, outputs, relativeBase)

      case 4 => // output
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        loop(memory, pc + 2, remainingInputs, outputs :+ p1, relativeBase)

      case 5 => // jump-if-true
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val nextPc = if p1 != 0 then p2.toInt else pc + 3
        loop(memory, nextPc, remainingInputs, outputs, relativeBase)

      case 6 => // jump-if-false
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val nextPc = if p1 == 0 then p2.toInt else pc + 3
        loop(memory, nextPc, remainingInputs, outputs, relativeBase)

      case 7 => // less than
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val p3 = writePos(memory, pc, instruction, 2, relativeBase)
        loop(
          memory.updated(p3, if p1 < p2 then 1L else 0L),
          pc + 4,
          remainingInputs,
          outputs,
          relativeBase,
        )

      case 8 => // equals
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        val p2 = readParam(memory, pc, instruction, 1, relativeBase)
        val p3 = writePos(memory, pc, instruction, 2, relativeBase)
        loop(
          memory.updated(p3, if p1 == p2 then 1L else 0L),
          pc + 4,
          remainingInputs,
          outputs,
          relativeBase,
        )

      case 9 => // adjust relative base
        val p1 = readParam(memory, pc, instruction, 0, relativeBase)
        loop(memory, pc + 2, remainingInputs, outputs, relativeBase + p1.toInt)

      case 99 => Result(memory, outputs)
      case _  => Result(memory, outputs)

  end loop

  loop(program, 0, inputs, List.empty, 0)
end execute
