package aoc2019.day23

import scala.annotation.tailrec

/** Day 23: Category Six — Intcode network with 50 computers.
  *
  * Part 1: find the Y value of the first packet sent to address 255.
  */

private final case class ComputerState(
    state: VMState,
    queue: Vector[(Long, Long)],
    pendingOutputs: Vector[Long],
)

private def initialComputers(program: Memory, numComputers: Int): Vector[ComputerState] = Vector
  .tabulate(numComputers): addr =>
    val (state, _, _) = step(VMState.initial(program), Seq(addr.toLong))
    ComputerState(state, Vector.empty, Vector.empty)

private def deliverOutput(
    computers: Vector[ComputerState],
    index: Int,
    output: Long,
    numComputers: Int,
): (Vector[ComputerState], Option[Long]) =
  val pending = computers(index).pendingOutputs :+ output
  if pending.length >= 3 then
    val dest = pending(0)
    val x = pending(1)
    val y = pending(2)
    val remaining = pending.drop(3)
    val withPending = computers.updated(index, computers(index).copy(pendingOutputs = remaining))
    if dest == 255L then (withPending, Some(y))
    else if dest >= 0L && dest < numComputers.toLong then
      val target = dest.toInt
      val targetComputer = withPending(target)
      val updated = withPending
        .updated(target, targetComputer.copy(queue = targetComputer.queue :+ (x, y)))
      (updated, None)
    else (withPending, None)
  else
    val updated = computers.updated(index, computers(index).copy(pendingOutputs = pending))
    (updated, None)
end deliverOutput

@tailrec
private def runComputer(
    computers: Vector[ComputerState],
    index: Int,
    inputs: Seq[Long],
    numComputers: Int,
): (Vector[ComputerState], Option[Long]) =
  val (newState, output, _) = step(computers(index).state, inputs)
  val updated = computers.updated(index, computers(index).copy(state = newState))
  output match
    case Some(value) =>
      val (delivered, answer) = deliverOutput(updated, index, value, numComputers)
      answer match
        case Some(y) => (delivered, Some(y))
        case None    => runComputer(delivered, index, inputs, numComputers)
    case None => (updated, None)
end runComputer

private enum NetworkOutcome:
  case Found(value: Long)
  case Running(computers: Vector[ComputerState])

@tailrec
private def processComputers(
    computers: Vector[ComputerState],
    index: Int,
    numComputers: Int,
): NetworkOutcome =
  if index >= numComputers then NetworkOutcome.Running(computers)
  else if computers(index).state.halted then processComputers(computers, index + 1, numComputers)
  else
    val computer = computers(index)
    val (inputs, queue) =
      if computer.queue.nonEmpty then
        val (x, y) = computer.queue.head
        (Seq(x, y), computer.queue.tail)
      else (Seq(-1L), computer.queue)
    val withQueue = computers.updated(index, computer.copy(queue = queue))
    val (updated, answer) = runComputer(withQueue, index, inputs, numComputers)
    answer match
      case Some(y) => NetworkOutcome.Found(y)
      case None    => processComputers(updated, index + 1, numComputers)
end processComputers

@tailrec
private def simulateNetwork(computers: Vector[ComputerState], numComputers: Int): Long =
  processComputers(computers, 0, numComputers) match
    case NetworkOutcome.Found(y)         => y
    case NetworkOutcome.Running(updated) =>
      if updated.forall(_.state.halted) then -1L else simulateNetwork(updated, numComputers)

def part1(input: Input): Long = simulateNetwork(initialComputers(input.program, 50), 50)
