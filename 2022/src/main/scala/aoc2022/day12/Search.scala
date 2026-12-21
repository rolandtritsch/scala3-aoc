package aoc2022.day12

import scala.collection.immutable.Queue

/** Shortest number of steps from start to goal, or None when no route exists. */
def shortestPath(heightmap: Heightmap, start: Position, goal: Position): Option[Int] =
  shortestPathFrom(heightmap, Seq(start), goal)

/** Shortest number of steps to goal from any of the starting squares. */
def shortestPathFrom(heightmap: Heightmap, starts: Seq[Position], goal: Position): Option[Int] =
  val validStarts = starts.filter(contains(heightmap, _)).toSet
  // An immutable FIFO queue is the BFS frontier: cells leave it in nondecreasing distance order.
  def loop(frontier: Queue[(Position, Int)], visited: Set[Position]): Option[Int] =
    frontier.dequeueOption match
      case None                               => None
      case Some(((position, distance), rest)) =>
        if position == goal then Some(distance)
        else
          val next = neighbors(position).filter(canMove(heightmap, position))
            .filterNot(visited.contains)
          loop(rest.enqueueAll(next.map(neighbor => (neighbor, distance + 1))), visited ++ next)
  end loop
  if validStarts.isEmpty || !contains(heightmap, goal) then None
  else loop(Queue.from(validStarts.map(start => (start, 0))), validStarts)
end shortestPathFrom

/** True when the move stays in bounds and climbs by at most one level. */
private def canMove(heightmap: Heightmap, from: Position)(to: Position): Boolean =
  contains(heightmap, to) && heightmap.heights.get(from).exists(fromHeight =>
    heightmap.heights.get(to).exists(toHeight => canStepTo(fromHeight, toHeight))
  )
