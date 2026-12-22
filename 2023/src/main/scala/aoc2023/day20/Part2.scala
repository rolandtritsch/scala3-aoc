package aoc2023.day20

import scala.annotation.tailrec

/** The module name that turns the final machine on. */
private val rxName: String = "rx"

/** Fewest button presses that deliver a single low pulse to rx, or None when the network cannot.
  *
  * rx is fed by a single conjunction gate. A conjunction sends low once it remembers a high pulse
  * from every input, and in these networks each gate input pulses high once per cycle with its
  * first high pulse at the end of that first cycle. The gate first remembers every input high on
  * the least common multiple of those first-high presses.
  */
def part2(network: Network): Option[Long] =
  for
    gate <- rxGate(network)
    inputs <- gateInputs(network, gate)
    firstHighs <- firstHighPresses(network, gate, inputs)
    answer <- leastCommonMultiple(firstHighs.values.toSeq)
  yield answer
end part2

/** The conjunction module whose destination is rx, when exactly one such gate exists. */
private def rxGate(network: Network): Option[Module] = PartialFunction
  .condOpt(network.modules.values.filter(module => module.destinations.contains(rxName)).toSeq) {
    case Seq(gate) if gate.kind == ModuleKind.Conjunction => gate
  }

/** The gate's input modules, when the gate has at least one. */
private def gateInputs(network: Network, gate: Module): Option[Set[String]] = network.inputs
  .get(gate.name).filter(_.nonEmpty)

/** First press on which each gate input delivered a high pulse to the gate, or None when one never
  * does.
  *
  * A configuration already seen and pressed from proves the remaining presses only replay pulses
  * already delivered, so a still-missing high pulse never arrives.
  */
private def firstHighPresses(
    network: Network,
    gate: Module,
    inputs: Set[String],
): Option[Map[String, Long]] = observeFirstHighs(
  network,
  gate,
  inputs,
  initialState(network),
  press = 1L,
  seen = Set.empty,
  firstHighs = Map.empty,
)
end firstHighPresses

/** One press step of the first-high-pulse search. */
@tailrec
private def observeFirstHighs(
    network: Network,
    gate: Module,
    inputs: Set[String],
    state: SimulationState,
    press: Long,
    seen: Set[SimulationState],
    firstHighs: Map[String, Long],
): Option[Map[String, Long]] =
  if firstHighs.keySet == inputs then Some(firstHighs)
  else if seen.contains(configuration(state)) then None
  else
    val (nextState, delivered) = pressButtonDelivering(network, state)
    val newHighs = delivered.collect {
      case record
        if record.to == gate.name && record.pulse == Pulse.High && inputs.contains(record.from) &&
          !firstHighs.contains(record.from) => record.from -> press
    }
    observeFirstHighs(
      network,
      gate,
      inputs,
      nextState,
      press + 1L,
      seen + configuration(state),
      firstHighs ++ newHighs,
    )
end observeFirstHighs

/** The routing-relevant part of a state: pulse counts never change how pulses are routed. */
private def configuration(state: SimulationState): SimulationState = state
  .copy(lowCount = 0L, highCount = 0L)

/** Least common multiple of every value, or None when a product exceeds a Long. */
private def leastCommonMultiple(values: Seq[Long]): Option[Long] = values
  .foldLeft(Option(1L)) { (product, value) =>
    product.flatMap { current =>
      val divisor = greatestCommonDivisor(current, value)
      val scaled = current / divisor
      Option.unless(scaled > Long.MaxValue / value)(scaled * value)
    }
  }
end leastCommonMultiple

/** Greatest common divisor of two positive counts. */
@tailrec
private def greatestCommonDivisor(first: Long, second: Long): Long =
  if second == 0L then first else greatestCommonDivisor(second, first % second)
