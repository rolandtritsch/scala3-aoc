package aoc2017.day22

import scala.annotation.tailrec

/** The number of bursts the second part runs. */
val part2Bursts: Int = 10000000

/** The initial evolved state: a clean, upward-facing carrier on the supplied map. */
def evolvedStart(graph: Graph): EvolvedCarrierState = EvolvedCarrierState(
  graph.infectedPositions.map(position => position -> NodeState.Infected).toMap,
  Position(0, 0),
  Direction.Up,
)

/** How many of `part2Bursts` bursts cause a node to become infected. */
def part2(graph: Graph): Int = simulateEvolved(evolvedStart(graph), part2Bursts)

/** Run `bursts` evolved bursts, counting how many turn a weakened node infected. */
def simulateEvolved(start: EvolvedCarrierState, bursts: Int): Int = evolvedFrom(start, bursts, 0)

@tailrec
private def evolvedFrom(state: EvolvedCarrierState, remaining: Int, infections: Int): Int =
  if remaining == 0 then infections
  else
    val (next, newlyInfected) = evolvedBurst(state)
    evolvedFrom(next, remaining - 1, infections + (if newlyInfected then 1 else 0))

/** Perform one evolved burst: turn, advance the node's state, then step forward.
  *
  * Returns the state after the burst and whether the burst infected it (weakened becomes infected).
  */
private def evolvedBurst(state: EvolvedCarrierState): (EvolvedCarrierState, Boolean) =
  val current = state.nodes.getOrElse(state.position, NodeState.Clean)
  val newDirection = current match
    case NodeState.Clean    => state.direction.turnLeft
    case NodeState.Weakened => state.direction
    case NodeState.Infected => state.direction.turnRight
    case NodeState.Flagged  => state.direction.reverse
  val nextState = current match
    case NodeState.Clean    => NodeState.Weakened
    case NodeState.Weakened => NodeState.Infected
    case NodeState.Infected => NodeState.Flagged
    case NodeState.Flagged  => NodeState.Clean
  val newNodes =
    if nextState == NodeState.Clean then state.nodes - state.position
    else state.nodes.updated(state.position, nextState)
  val newPosition = state.position.step(newDirection)
  (EvolvedCarrierState(newNodes, newPosition, newDirection), current == NodeState.Weakened)
end evolvedBurst
