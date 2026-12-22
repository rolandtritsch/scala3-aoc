package aoc2024.day16

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap

/** Lowest possible score for a reindeer to travel from S to E, or `None` when E is unreachable. */
def part1(maze: Maze): Option[Int] =
  val start = ReindeerState(maze.start, Direction.East)
  search(maze, TreeMap(0 -> Set(start)), Map(start -> 0))

/** Dijkstra over (position, facing) states, popping the lowest-score frontier bucket first. */
@tailrec
private def search(
    maze: Maze,
    frontier: TreeMap[Int, Set[ReindeerState]],
    distances: Map[ReindeerState, Int],
): Option[Int] = frontier.headOption match
  case None                     => None
  case Some((distance, states)) =>
    val remaining = frontier - distance
    val active = states.filter(state => distances.get(state).contains(distance))
    if active.exists(_.position == maze.end) then Some(distance)
    else
      val (nextFrontier, nextDistances) = active
        .foldLeft((remaining, distances)) { case ((currentFrontier, currentDistances), state) =>
          relax(maze, state, distance, currentFrontier, currentDistances)
        }
      search(maze, nextFrontier, nextDistances)
end search

/** Relax the forward move and both rotations from `state` at `distance`. */
private def relax(
    maze: Maze,
    state: ReindeerState,
    distance: Int,
    frontier: TreeMap[Int, Set[ReindeerState]],
    distances: Map[ReindeerState, Int],
): (TreeMap[Int, Set[ReindeerState]], Map[ReindeerState, Int]) = transitions(maze, state)
  .foldLeft((frontier, distances)) {
    case ((currentFrontier, currentDistances), (candidate, stepCost)) =>
      val candidateDistance = distance + stepCost
      if currentDistances.get(candidate).forall(candidateDistance < _) then
        val updatedFrontier = currentFrontier.updatedWith(candidateDistance) {
          case Some(states) => Some(states + candidate)
          case None         => Some(Set(candidate))
        }
        (updatedFrontier, currentDistances.updated(candidate, candidateDistance))
      else (currentFrontier, currentDistances)
  }
end relax

/** The forward move and both 90-degree rotations available from `state`. */
private def transitions(maze: Maze, state: ReindeerState): Seq[(ReindeerState, Int)] =
  val ahead = step(state.position, state.facing)
  val forward: Seq[(ReindeerState, Int)] =
    if isOpen(maze, ahead) then Seq((ReindeerState(ahead, state.facing), 1)) else Seq.empty
  val turns = Seq(
    (ReindeerState(state.position, turnClockwise(state.facing)), 1000),
    (ReindeerState(state.position, turnCounterClockwise(state.facing)), 1000),
  )
  turns ++ forward
end transitions
