package aoc2017.day22

import scala.annotation.tailrec

/** The number of bursts the first part runs. */
val part1Bursts: Int = 10000

/** How many of `part1Bursts` bursts cause a node to become infected. */
def part1(graph: Graph): Int =
  val start = CarrierState(graph.infectedPositions, Position(0, 0), Direction.Up)
  simulate(start, part1Bursts)

/** Run `bursts` bursts of virus activity, counting how many of them infect a clean node. */
def simulate(start: CarrierState, bursts: Int): Int = simulateFrom(start, bursts, 0)

@tailrec
private def simulateFrom(state: CarrierState, remaining: Int, infections: Int): Int =
  if remaining == 0 then infections
  else
    val (next, newlyInfected) = burst(state)
    simulateFrom(next, remaining - 1, infections + (if newlyInfected then 1 else 0))

/** Perform a single burst: turn, toggle the current node, then step forward.
  *
  * Returns the state after the burst and whether the burst infected a previously clean node.
  */
def burst(state: CarrierState): (CarrierState, Boolean) =
  val isInfected = state.infected.contains(state.position)
  val newDirection = if isInfected then state.direction.turnRight else state.direction.turnLeft
  val newInfected = state.infected.contains(state.position) match
    case true  => state.infected - state.position
    case false => state.infected + state.position
  val newPosition = state.position.step(newDirection)
  (CarrierState(newInfected, newPosition, newDirection), !isInfected)
end burst
