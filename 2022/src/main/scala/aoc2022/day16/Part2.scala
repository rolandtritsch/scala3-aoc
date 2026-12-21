package aoc2022.day16

import scala.annotation.tailrec

/** Most pressure released in 26 minutes by you and the elephant working in parallel. */
def part2(input: Input): Int = twoAgentPressure(networkOf(input), 26)

/** Most pressure two agents release by opening disjoint valves, each within `minutes` minutes.
  *
  * The agents never share a valve: opening an already-open valve releases nothing, so any optimal
  * plan splits the valves into two disjoint sets. The answer is therefore the best pair of disjoint
  * sets' single-agent pressures.
  */
private[day16] def twoAgentPressure(network: Network, minutes: Int): Int =
  val maskCount = 1 << network.flows.size
  val best = bestPressureByMask(reachableStates(network, minutes))
  // A local Int array is the in-place accumulator for the subset-max transform: each pass folds
  // one valve's bit into the masks that contain it.
  val bestSubset = Array.tabulate(maskCount)(mask => best.getOrElse(mask, 0))
  for
    bit <- 0 until network.flows.size
    mask <- 0 until maskCount if (mask & (1 << bit)) != 0
  do bestSubset.update(mask, bestSubset(mask) max bestSubset(mask ^ (1 << bit)))
  val full = maskCount - 1
  (0 until maskCount)
    .foldLeft(0)((answer, mask) => (bestSubset(mask) + bestSubset(full ^ mask)) max answer)
end twoAgentPressure

/** Every state one agent can reach within `minutes` minutes, best pressure per distinct state. */
private def reachableStates(network: Network, minutes: Int): Seq[AgentState] =
  val initial = AgentState(0, startPosition(network), minutes, 0)
  @tailrec
  def loop(frontier: Seq[AgentState], all: Seq[AgentState]): Seq[AgentState] =
    if frontier.isEmpty then all
    else
      val next = bestPressurePerState(frontier.flatMap(state => expand(network, state)))
      loop(next, all ++ frontier)
  loop(Seq(initial), Seq.empty)
end reachableStates

/** States reached by moving to one unopened valve and spending a minute opening it. */
private def expand(network: Network, state: AgentState): Seq[AgentState] =
  (0 until network.flows.size).flatMap { next =>
    if (state.mask & (1 << next)) != 0 then None
    else
      distanceTo(network, state.position, next).flatMap { distance =>
        val remaining = state.minutesLeft - distance - 1
        Option.unless(remaining <= 0)(AgentState(
          state.mask | (1 << next),
          next,
          remaining,
          state.pressure + remaining * network.flows(next),
        ))
      }
  }
end expand

/** Highest-pressure arrival for each (mask, position, minutesLeft) combination. */
private def bestPressurePerState(states: Seq[AgentState]): Seq[AgentState] = states
  .groupMapReduce(state => (state.mask, state.position, state.minutesLeft))(_.pressure)(_ max _)
  .map { case ((mask, position, minutesLeft), pressure) =>
    AgentState(mask, position, minutesLeft, pressure)
  }.toSeq

/** Highest pressure reachable for each set of opened valves, indexed by its bit mask. */
private def bestPressureByMask(states: Seq[AgentState]): Map[Int, Int] = states
  .foldLeft(Map.empty[Int, Int]) { (best, state) =>
    best.get(state.mask) match
      case Some(existing) if existing >= state.pressure => best
      case _                                            => best.updated(state.mask, state.pressure)
  }
end bestPressureByMask
