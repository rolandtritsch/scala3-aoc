package aoc2024.day16

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap

/** Shortest cost from `sources` to every reachable reindeer state under `edges`. */
def shortestDistances(
    maze: Maze,
    sources: Seq[ReindeerState],
    edges: (Maze, ReindeerState) => Seq[(ReindeerState, Int)],
): Map[ReindeerState, Int] =
  val frontier = TreeMap(0 -> sources.toSet)
  dijkstra(maze, edges, frontier, sources.map(_ -> 0).toMap)
end shortestDistances

/** Pop the lowest-score frontier bucket, relax its states, and repeat until the frontier is empty.
  */
@tailrec
private def dijkstra(
    maze: Maze,
    edges: (Maze, ReindeerState) => Seq[(ReindeerState, Int)],
    frontier: TreeMap[Int, Set[ReindeerState]],
    distances: Map[ReindeerState, Int],
): Map[ReindeerState, Int] = frontier.headOption match
  case None                     => distances
  case Some((distance, states)) =>
    val remaining = frontier - distance
    val active = states.filter(state => distances.get(state).contains(distance))
    val (nextFrontier, nextDistances) = active
      .foldLeft((remaining, distances)) { case ((currentFrontier, currentDistances), state) =>
        relax(maze, edges, state, distance, currentFrontier, currentDistances)
      }
    dijkstra(maze, edges, nextFrontier, nextDistances)
end dijkstra

/** Relax every outgoing edge of `state` reached at `distance`. */
private def relax(
    maze: Maze,
    edges: (Maze, ReindeerState) => Seq[(ReindeerState, Int)],
    state: ReindeerState,
    distance: Int,
    frontier: TreeMap[Int, Set[ReindeerState]],
    distances: Map[ReindeerState, Int],
): (TreeMap[Int, Set[ReindeerState]], Map[ReindeerState, Int]) = edges(maze, state)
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
