package aoc2019.day23

import scala.annotation.tailrec

/** Day 23: Category Six — Intcode network with 50 computers.
  *
  * Part 2: find the first Y value delivered by the NAT to computer 0 twice in a row.
  */

private final case class NetworkComputer(
    state: VMState,
    queue: Vector[(Long, Long)],
    pendingInputs: Vector[Long],
    outputs: Vector[Long],
    idle: Boolean,
)

private final case class Network(
    computers: Vector[NetworkComputer],
    natPacket: Option[(Long, Long)],
    lastDeliveredY: Option[Long],
)

private def nextInput(computer: NetworkComputer): (Option[Long], NetworkComputer) =
  if computer.pendingInputs.nonEmpty then
    (Some(computer.pendingInputs.head), computer.copy(pendingInputs = computer.pendingInputs.tail))
  else if computer.queue.nonEmpty then
    val (x, y) = computer.queue.head
    (Some(x), computer.copy(queue = computer.queue.tail, pendingInputs = Vector(y)))
  else (None, computer)
end nextInput

private def processOutput(network: Network, index: Int, value: Long): Network =
  val computer = network.computers(index)
  val outputs = computer.outputs :+ value
  if outputs.length >= 3 then
    val dest = outputs(0)
    val x = outputs(1)
    val y = outputs(2)
    val remaining = outputs.drop(3)
    val withOutputs = network.computers.updated(index, computer.copy(outputs = remaining))
    val network1 = network.copy(computers = withOutputs)
    if dest == 255L then network1.copy(natPacket = Some((x, y)))
    else if dest >= 0L && dest < withOutputs.length.toLong then
      val target = dest.toInt
      val targetComputer = withOutputs(target)
      network1.copy(computers =
        withOutputs.updated(target, targetComputer.copy(queue = targetComputer.queue :+ (x, y)))
      )
    else network1
  else network.copy(computers = network.computers.updated(index, computer.copy(outputs = outputs)))
end processOutput

private def runNetworkComputer(network: Network, index: Int, numComputers: Int): Network =
  val cleared = network.computers.updated(index, network.computers(index).copy(idle = false))
  runComputerLoop(
    network.copy(computers = cleared),
    index,
    waitingForInput = true,
    blocked = false,
    numComputers,
  )
end runNetworkComputer

@tailrec
private def runComputerLoop(
    network: Network,
    index: Int,
    waitingForInput: Boolean,
    blocked: Boolean,
    numComputers: Int,
): Network =
  val computer = network.computers(index)
  if blocked || computer.state.halted then network
  else if waitingForInput then
    val (input, withInput) = nextInput(computer)
    val withInputNet = network.copy(computers = network.computers.updated(index, withInput))
    val (newState, output, needsInput) = input match
      case Some(value) => step(withInput.state, Seq(value))
      case None        => step(withInput.state, Seq(-1L))
    val stepped = withInputNet.computers
      .updated(index, withInputNet.computers(index).copy(state = newState))
    val netAfterStep = withInputNet.copy(computers = stepped)
    output match
      case Some(value) =>
        val netAfterOutput = processOutput(netAfterStep, index, value)
        runComputerLoop(netAfterOutput, index, false, false, numComputers)
      case None =>
        if needsInput then
          if input.isEmpty then
            val idleComputer = netAfterStep.computers(index).copy(idle = true)
            val netAfterIdle = netAfterStep
              .copy(computers = netAfterStep.computers.updated(index, idleComputer))
            runComputerLoop(netAfterIdle, index, true, true, numComputers)
          else runComputerLoop(netAfterStep, index, true, false, numComputers)
        else runComputerLoop(netAfterStep, index, true, true, numComputers)
  else
    val (newState, output, needsInput) = step(computer.state, Seq.empty)
    val stepped = network.computers.updated(index, computer.copy(state = newState))
    val netAfterStep = network.copy(computers = stepped)
    output match
      case Some(value) =>
        val netAfterOutput = processOutput(netAfterStep, index, value)
        runComputerLoop(netAfterOutput, index, false, false, numComputers)
      case None =>
        if needsInput then runComputerLoop(netAfterStep, index, true, false, numComputers)
        else runComputerLoop(netAfterStep, index, false, true, numComputers)
end runComputerLoop

private def runRound(network: Network, numComputers: Int): Network = network.computers.indices
  .foldLeft(network): (net, index) =>
    runNetworkComputer(net, index, numComputers)

@tailrec
private def simulatePart2(network: Network, numComputers: Int): Long =
  val afterRound = runRound(network, numComputers)
  val allIdle = afterRound.computers
    .forall(c => c.idle && c.queue.isEmpty && c.pendingInputs.isEmpty)
  if !allIdle then simulatePart2(afterRound, numComputers)
  else
    afterRound.natPacket match
      case Some((x, y)) => afterRound.lastDeliveredY match
          case Some(previous) if previous == y => y
          case _                               =>
            val nextNetwork = afterRound.copy(
              lastDeliveredY = Some(y),
              computers = afterRound.computers.updated(
                0,
                afterRound.computers(0).copy(queue = afterRound.computers(0).queue :+ (x, y)),
              ),
            )
            simulatePart2(nextNetwork, numComputers)
      case None => -1L
end simulatePart2

def part2(input: Input): Long =
  val numComputers = 50
  val computers = Vector.tabulate(numComputers): addr =>
    NetworkComputer(
      VMState.initial(input.program),
      Vector.empty,
      Vector(addr.toLong),
      Vector.empty,
      idle = false,
    )
  simulatePart2(Network(computers, None, None), numComputers)
end part2
