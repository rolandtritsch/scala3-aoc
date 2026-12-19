package aoc2019.day07

import scala.annotation.tailrec

import aoc2019.day05.Memory

/** State of a paused Intcode computer. */
final case class AmpState(memory: Memory, pc: Int)

/** Resume an Intcode program from a saved state, running until it produces an output or halts.
  * @return
  *   (new state, None if halted, Some(output) if output produced)
  */
@tailrec
def resume(memory: Memory, pc: Int, inputs: Seq[Int]): (AmpState, Option[Int]) =
  val instruction = memory(pc)
  val opcode = instruction % 100

  opcode match
    case 1 => // add
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      val p3 = writePos(memory, pc, 2)
      resume(memory.updated(p3, p1 + p2), pc + 4, inputs)

    case 2 => // multiply
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      val p3 = writePos(memory, pc, 2)
      resume(memory.updated(p3, p1 * p2), pc + 4, inputs)

    case 3 => // input
      val p1 = writePos(memory, pc, 0)
      val input = inputs.head
      resume(memory.updated(p1, input), pc + 2, inputs.tail)

    case 4 => // output
      val p1 = readParam(memory, pc, instruction, 0)
      (AmpState(memory, pc + 2), Some(p1))

    case 5 => // jump-if-true
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      resume(memory, if p1 != 0 then p2 else pc + 3, inputs)

    case 6 => // jump-if-false
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      resume(memory, if p1 == 0 then p2 else pc + 3, inputs)

    case 7 => // less than
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      val p3 = writePos(memory, pc, 2)
      resume(memory.updated(p3, if p1 < p2 then 1 else 0), pc + 4, inputs)

    case 8 => // equals
      val p1 = readParam(memory, pc, instruction, 0)
      val p2 = readParam(memory, pc, instruction, 1)
      val p3 = writePos(memory, pc, 2)
      resume(memory.updated(p3, if p1 == p2 then 1 else 0), pc + 4, inputs)

    case 99 => (AmpState(memory, pc), None)
    case _  => (AmpState(memory, pc), None) // halt on unknown opcode
end resume

/** Run one amplifier with its phase setting and input signal, returning the output and new state.
  * On the first call (pc == 0) the phase setting is provided as the very first input; subsequent
  * calls only provide the signal.
  */
private def runAmp(
    memory: Memory,
    state: AmpState,
    phase: Int,
    signal: Int,
): (AmpState, Option[Int]) =
  val inputs = if state.pc == 0 then Seq(phase, signal) else Seq(signal)
  resume(state.memory, state.pc, inputs)
end runAmp

/** Process one full cycle through all five amplifiers A→E.
  * @return
  *   (new states, whether any amplifier produced output, signal after E)
  */
@tailrec
private def chain(
    states: Vector[AmpState],
    phases: Seq[Int],
    idx: Int,
    signal: Int,
    lastEOutput: Int,
): (Vector[AmpState], Boolean, Int) =
  if idx >= 5 then (states, true, lastEOutput)
  else
    runAmp(states(idx).memory, states(idx), phases(idx), signal) match
      case (newState, None)         => (states.updated(idx, newState), false, lastEOutput)
      case (newState, Some(output)) =>
        val newStates = states.updated(idx, newState)
        val newLastEOutput = if idx == 4 then output else lastEOutput
        chain(newStates, phases, idx + 1, output, newLastEOutput)
end chain

/** Run the feedback loop until all amplifiers halt.
  * @return
  *   the last output from amplifier E
  */
@tailrec
private def feedbackLoop(
    states: Vector[AmpState],
    phases: Seq[Int],
    signal: Int,
    lastEOutput: Int,
): Int =
  val (newStates, anyOutput, eOutput) = chain(states, phases, 0, signal, lastEOutput)
  if anyOutput then feedbackLoop(newStates, phases, eOutput, eOutput) else eOutput
end feedbackLoop

/** Find the highest signal that can be sent to the thrusters using the feedback loop arrangement
  * with phase settings 5-9.
  */
def part2(input: Input): Int =
  val program = input.program
  val initialStates = Vector.fill(5)(AmpState(program, 0))

  (5 to 9).permutations.map(phases => feedbackLoop(initialStates, phases, 0, 0)).max

// --- Parameter handling helpers (mirrored from day05 for independence) ---

private def paramMode(instruction: Int, paramIndex: Int): Int = instruction match
  case _ if paramIndex == 0 => (instruction / 100) % 10
  case _ if paramIndex == 1 => (instruction / 1000) % 10
  case _ if paramIndex == 2 => (instruction / 10000) % 10

private def readParam(memory: Memory, pc: Int, instruction: Int, paramIndex: Int): Int =
  val mode = paramMode(instruction, paramIndex)
  val value = memory(pc + paramIndex + 1)
  if mode == 0 then memory(value) else value

private def writePos(memory: Memory, pc: Int, paramIndex: Int): Int = memory(pc + paramIndex + 1)
