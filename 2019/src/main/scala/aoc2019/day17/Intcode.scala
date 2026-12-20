package aoc2019.day17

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
end Memory

/** The state of a paused Intcode computer, ready to be resumed. */
final case class VMState(memory: Memory, pc: Int, relativeBase: Int, halted: Boolean)

object VMState:
  def initial(program: Memory): VMState = VMState(program, 0, 0, false)
end VMState

private def paramMode(instruction: Long, paramIndex: Int): Long = instruction match
  case _ if paramIndex == 0 => (instruction / 100) % 10
  case _ if paramIndex == 1 => (instruction / 1000) % 10
  case _ if paramIndex == 2 => (instruction / 10000) % 10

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
    case _ => value.toInt
end writePos

@tailrec
def resume(state: VMState, inputs: Seq[Long]): (VMState, Option[Long]) =
  if state.halted then (state, None)
  else
    val instruction = state.memory(state.pc)
    val opcode = (instruction % 100).toInt

    opcode match
      case 1 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        resume(state.copy(memory = state.memory.updated(p3, p1 + p2), pc = state.pc + 4), inputs)

      case 2 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        resume(state.copy(memory = state.memory.updated(p3, p1 * p2), pc = state.pc + 4), inputs)

      case 3 =>
        if inputs.isEmpty then
          (state, None)
        else
          val p1 = writePos(state.memory, state.pc, instruction, 0, state.relativeBase)
          val input = inputs.head
          resume(
            state.copy(memory = state.memory.updated(p1, input), pc = state.pc + 2),
            inputs.tail,
          )

      case 4 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        (state.copy(pc = state.pc + 2), Some(p1))

      case 5 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val nextPc = if p1 != 0 then p2.toInt else state.pc + 3
        resume(state.copy(pc = nextPc), inputs)

      case 6 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val nextPc = if p1 == 0 then p2.toInt else state.pc + 3
        resume(state.copy(pc = nextPc), inputs)

      case 7 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        resume(
          state
            .copy(memory = state.memory.updated(p3, if p1 < p2 then 1L else 0L), pc = state.pc + 4),
          inputs,
        )

      case 8 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        resume(
          state.copy(
            memory = state.memory.updated(p3, if p1 == p2 then 1L else 0L),
            pc = state.pc + 4,
          ),
          inputs,
        )

      case 9 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        resume(state.copy(pc = state.pc + 2, relativeBase = state.relativeBase + p1.toInt), inputs)

      case 99 => (state.copy(halted = true), None)
      case _  => (state.copy(halted = true), None)

end resume

def runToCompletion(state: VMState, inputs: Seq[Long]): (VMState, Seq[Long]) =
  @tailrec
  def loop(
      currentState: VMState,
      remainingInputs: Seq[Long],
      outputs: Seq[Long],
  ): (VMState, Seq[Long]) =
    val (newState, maybeOutput) = resume(currentState, remainingInputs)
    maybeOutput match
      case Some(value) => loop(newState, remainingInputs, outputs :+ value)
      case None        =>
        if newState.halted then (newState, outputs)
        else
          (newState, outputs)
  end loop

  loop(state, inputs, Seq.empty)
end runToCompletion
