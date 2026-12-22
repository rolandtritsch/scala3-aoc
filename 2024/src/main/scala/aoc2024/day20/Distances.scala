package aoc2024.day20

import scala.annotation.tailrec

/** Shortest track-only step count from `origin` to every reachable track position. */
def trackDistances(racetrack: Racetrack, origin: Position): Map[Position, Int] =
  advance(racetrack, Seq(origin), 0, Map(origin -> 0))

/** Expand one breadth-first frontier layer until no new track position is reached. */
@tailrec
private def advance(
    racetrack: Racetrack,
    frontier: Seq[Position],
    distance: Int,
    visited: Map[Position, Int],
): Map[Position, Int] =
  val next = frontier.flatMap(neighbors).distinct
    .filter(position => !visited.contains(position) && isTrack(racetrack, position))
  if next.isEmpty then visited
  else
    advance(
      racetrack,
      next,
      distance + 1,
      visited ++ next.map(position => position -> (distance + 1)),
    )
end advance

/** The up, down, left, and right grid neighbors of a position. */
def neighbors(position: Position): Seq[Position] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
  .map((rowDelta, colDelta) => Position(position.row + rowDelta, position.col + colDelta))
