package aoc2023.day20

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** The initial state: every flip-flop off, every conjunction remembering low, no pulses counted. */
def initialState(network: Network): SimulationState = SimulationState(
  flipFlops = network.modules
    .collect { case (name, Module(_, ModuleKind.FlipFlop, _)) => name -> false },
  conjunctionHigh = network.modules
    .collect { case (name, Module(_, ModuleKind.Conjunction, _)) => name -> Set.empty[String] },
  lowCount = 0L,
  highCount = 0L,
)
end initialState

/** Push the button once and process every pulse it triggers. */
def pressButton(network: Network, state: SimulationState): SimulationState =
  val initialQueue = Queue(PulseRecord("button", "broadcaster", Pulse.Low))
  runQueue(network, initialQueue, state)

/** Process pending pulses in send order until the queue is empty. */
@tailrec
private def runQueue(
    network: Network,
    queue: Queue[PulseRecord],
    state: SimulationState,
): SimulationState = queue.dequeueOption match
  case None                      => state
  case Some((record, remaining)) =>
    val counted = countPulse(state, record.pulse)
    val (nextState, outgoing) = react(network, counted, record)
    val nextQueue = outgoing.foldLeft(remaining)((pending, pulse) => pending.enqueue(pulse))
    runQueue(network, nextQueue, nextState)
end runQueue

/** Push the button once and return the state with every pulse delivered during the press, in order.
  */
def pressButtonDelivering(
    network: Network,
    state: SimulationState,
): (SimulationState, Seq[PulseRecord]) =
  val initialQueue = Queue(PulseRecord("button", "broadcaster", Pulse.Low))
  runQueueRecording(network, initialQueue, state, List.empty)
end pressButtonDelivering

/** Process pending pulses, collecting each delivered pulse in reverse send order. */
@tailrec
private def runQueueRecording(
    network: Network,
    queue: Queue[PulseRecord],
    state: SimulationState,
    delivered: List[PulseRecord],
): (SimulationState, Seq[PulseRecord]) = queue.dequeueOption match
  case None                      => (state, delivered.reverse)
  case Some((record, remaining)) =>
    val counted = countPulse(state, record.pulse)
    val (nextState, outgoing) = react(network, counted, record)
    val nextQueue = outgoing.foldLeft(remaining)((pending, pulse) => pending.enqueue(pulse))
    runQueueRecording(network, nextQueue, nextState, record :: delivered)
end runQueueRecording

/** Count one delivered pulse of the given level. */
private def countPulse(state: SimulationState, pulse: Pulse): SimulationState = pulse match
  case Pulse.Low  => state.copy(lowCount = state.lowCount + 1)
  case Pulse.High => state.copy(highCount = state.highCount + 1)

/** Apply one received pulse to its destination module and return its outgoing pulses. */
private def react(
    network: Network,
    state: SimulationState,
    record: PulseRecord,
): (SimulationState, Seq[PulseRecord]) = network.modules.get(record.to) match
  case None                                                     => (state, Seq.empty)
  case Some(Module(_, ModuleKind.Untyped, _))                   => (state, Seq.empty)
  case Some(Module(name, ModuleKind.Broadcaster, destinations)) =>
    (state, outgoingPulses(name, destinations, record.pulse))
  case Some(Module(name, ModuleKind.FlipFlop, destinations)) => record.pulse match
      case Pulse.High => (state, Seq.empty)
      case Pulse.Low  =>
        val on = !state.flipFlops.getOrElse(name, false)
        val nextState = state.copy(flipFlops = state.flipFlops.updated(name, on))
        val outPulse = if on then Pulse.High else Pulse.Low
        (nextState, outgoingPulses(name, destinations, outPulse))
  case Some(Module(name, ModuleKind.Conjunction, destinations)) =>
    val remembered = state.conjunctionHigh.getOrElse(name, Set.empty)
    val updated = record.pulse match
      case Pulse.High => remembered + record.from
      case Pulse.Low  => remembered - record.from
    val inputNames = network.inputs.getOrElse(name, Set.empty)
    val outPulse = if inputNames.subsetOf(updated) then Pulse.Low else Pulse.High
    val nextState = state.copy(conjunctionHigh = state.conjunctionHigh.updated(name, updated))
    (nextState, outgoingPulses(name, destinations, outPulse))
end react

/** Pulses from a source to every destination, preserving destination order. */
private def outgoingPulses(
    source: String,
    destinations: Seq[String],
    pulse: Pulse,
): Seq[PulseRecord] = destinations.map(destination => PulseRecord(source, destination, pulse))
