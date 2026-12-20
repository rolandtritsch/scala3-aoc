package aoc2019.day23

import scala.collection.mutable

/** Day 23: Category Six — Intcode network with 50 computers.
  *
  * Part 1: find the Y value of the first packet sent to address 255.
  */
def part1(input: Input): Long =
  val numComputers = 50
  val program = input.program

  // Each computer has a VM state and a packet queue (X, Y pairs)
  case class Computer(var state: VMState, val queue: mutable.Queue[(Long, Long)])

  val computers = (0 until numComputers).toArray.map { addr =>
    val initialState = VMState.initial(program)
    // First input is the network address
    val (s1, _, _) = step(initialState, Seq(addr.toLong))
    Computer(s1, mutable.Queue.empty)
  }

  // Collect outputs into packets: we accumulate output values per computer
  // When we have 3 values (dest, x, y), we send the packet
  val pendingOutputs = Array.fill(numComputers)(mutable.Queue.empty[Long])

  var answer: Option[Long] = None

  // Network simulation loop
  while answer.isEmpty do
    for i <- 0 until numComputers do
      if !computers(i).state.halted then
        val comp = computers(i)

        // Prepare inputs: if queue has packets, take the next one
        // Otherwise provide -1
        val inputs: Seq[Long] =
          if comp.queue.nonEmpty then
            val (x, y) = comp.queue.dequeue()
            Seq(x, y)
          else Seq(-1L)

        // Run until we get an output or need input
        var curState = comp.state
        var done = false
        while !done && answer.isEmpty do
          val (newState, output, needsInput) = step(curState, inputs)
          curState = newState

          if output.isDefined then
            // Collect output
            pendingOutputs(i).enqueue(output.get)
            if pendingOutputs(i).size >= 3 then
              val dest = pendingOutputs(i).dequeue()
              val x = pendingOutputs(i).dequeue()
              val y = pendingOutputs(i).dequeue()
              if dest == 255L then
                answer = Some(y)
              else if dest >= 0 && dest < numComputers then
                computers(dest.toInt).queue.enqueue((x, y))
          else if needsInput then
            done = true
          else
            done = true // halted
        end while

        comp.state = curState

    // Safety check: if all computers are halted or idle (no packets flowing), stop
    if computers.forall(_.state.halted) && answer.isEmpty then
      answer = Some(-1L)

  answer.getOrElse(-1L)
end part1
