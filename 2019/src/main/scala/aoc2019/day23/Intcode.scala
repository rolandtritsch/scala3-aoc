package aoc2019.day23

import scala.annotation.tailrec

final case class Memory private (private val data: Vector[Long]):
  def apply(pos: Int): Long = if pos >= 0 && pos < data.length then data(pos) else 0L

  def updated(pos: Int, value: Long): Memory =
    if pos >= 0 && pos < data.length then Memory(data.updated(pos, value))
    else Memory(data.padTo(pos + 1, 0L).updated(pos, value))

end Memory

object Memory:
  def apply(values: Long*): Memory = Memory(values.toVector)
end Memory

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

/** Run the VM until it produces an output or needs input. Returns (newState, Option[output],
  * needsInput). needsInput is true when the VM is blocked on input instruction with no inputs
  * provided.
  */
@tailrec
def step(state: VMState, inputs: Seq[Long]): (VMState, Option[Long], Boolean) =
  if state.halted then (state, None, false)
  else
    val instruction = state.memory(state.pc)
    val opcode = (instruction % 100).toInt
    opcode match
      case 1 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        step(state.copy(memory = state.memory.updated(p3, p1 + p2), pc = state.pc + 4), inputs)
      case 2 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        step(state.copy(memory = state.memory.updated(p3, p1 * p2), pc = state.pc + 4), inputs)
      case 3 =>
        if inputs.isEmpty then (state, None, true)
        else
          val p1 = writePos(state.memory, state.pc, instruction, 0, state.relativeBase)
          step(
            state.copy(memory = state.memory.updated(p1, inputs.head), pc = state.pc + 2),
            inputs.tail,
          )
      case 4 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        (state.copy(pc = state.pc + 2), Some(p1), false)
      case 5 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        step(state.copy(pc = if p1 != 0 then p2.toInt else state.pc + 3), inputs)
      case 6 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        step(state.copy(pc = if p1 == 0 then p2.toInt else state.pc + 3), inputs)
      case 7 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        step(
          state
            .copy(memory = state.memory.updated(p3, if p1 < p2 then 1L else 0L), pc = state.pc + 4),
          inputs,
        )
      case 8 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        val p2 = readParam(state.memory, state.pc, instruction, 1, state.relativeBase)
        val p3 = writePos(state.memory, state.pc, instruction, 2, state.relativeBase)
        step(
          state.copy(
            memory = state.memory.updated(p3, if p1 == p2 then 1L else 0L),
            pc = state.pc + 4,
          ),
          inputs,
        )
      case 9 =>
        val p1 = readParam(state.memory, state.pc, instruction, 0, state.relativeBase)
        step(state.copy(pc = state.pc + 2, relativeBase = state.relativeBase + p1.toInt), inputs)
      case 99 => (state.copy(halted = true), None, false)
      case _  => (state.copy(halted = true), None, false)
end step
