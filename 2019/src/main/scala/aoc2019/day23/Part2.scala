package aoc2019.day23

import scala.collection.mutable

/** Day 23: Category Six — Intcode network with 50 computers.
  *
  * Part 2: find the first Y value delivered by the NAT to computer 0 twice in a row.
  */
def part2(input: Input): Long =
  val numComputers = 50
  val program = input.program

  final class Computer(val address: Int):
    var state: VMState = VMState.initial(program)
    val queue: mutable.Queue[(Long, Long)] = mutable.Queue.empty
    val pendingInputs: mutable.Queue[Long] = mutable.Queue(address.toLong)
    val outputs: mutable.Queue[Long] = mutable.Queue.empty
    var idle: Boolean = false

  val computers = Array.tabulate(numComputers)(new Computer(_))

  var natPacket: Option[(Long, Long)] = None
  var lastDeliveredY: Option[Long] = None
  var answer: Option[Long] = None

  def processOutput(computer: Computer, value: Long): Unit =
    computer.outputs.enqueue(value)
    if computer.outputs.length >= 3 then
      val dest = computer.outputs.dequeue()
      val x = computer.outputs.dequeue()
      val y = computer.outputs.dequeue()
      if dest == 255L then natPacket = Some((x, y))
      else if dest >= 0L && dest < numComputers.toLong then
        computers(dest.toInt).queue.enqueue((x, y))
  end processOutput

  def nextInput(computer: Computer): Option[Long] =
    if computer.pendingInputs.nonEmpty then Some(computer.pendingInputs.dequeue())
    else if computer.queue.nonEmpty then
      val (x, y) = computer.queue.dequeue()
      computer.pendingInputs.enqueue(x)
      computer.pendingInputs.enqueue(y)
      Some(computer.pendingInputs.dequeue())
    else None
  end nextInput

  def runComputer(computer: Computer): Unit =
    computer.idle = false
    var blocked = false
    var waitingForInput = true
    while !blocked && !computer.state.halted do
      if waitingForInput then
        val input = nextInput(computer)
        val (newState, output, needsInput) = input match
          case Some(value) => step(computer.state, Seq(value))
          case None        => step(computer.state, Seq(-1L))
        computer.state = newState
        output match
          case Some(value) =>
            waitingForInput = false
            processOutput(computer, value)
          case None =>
            if needsInput then
              if input.isEmpty then
                blocked = true
                computer.idle = true
            else blocked = true
      else
        val (newState, output, needsInput) = step(computer.state, Seq.empty)
        computer.state = newState
        output match
          case Some(value) => processOutput(computer, value)
          case None        => if needsInput then waitingForInput = true else blocked = true
    end while
  end runComputer

  while answer.isEmpty do
    computers.foreach(runComputer)
    val allIdle = computers.forall(c => c.idle && c.queue.isEmpty && c.pendingInputs.isEmpty)
    if allIdle then
      natPacket match
        case Some((x, y)) => lastDeliveredY match
            case Some(previous) if previous == y => answer = Some(y)
            case _                               =>
              lastDeliveredY = Some(y)
              computers(0).queue.enqueue((x, y))
        case None => answer = Some(-1L)

  answer.getOrElse(-1L)
end part2
