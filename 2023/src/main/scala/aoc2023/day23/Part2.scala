package aoc2023.day23

/** Number of steps in the longest hike from start to goal, treating slopes as ordinary path. */
def part2(trailMap: TrailMap): Option[Int] =
  longestOpenHike(buildGraph(trailMap, respectSlopes = false), trailMap.start, trailMap.goal)

/** Longest simple path through the compressed graph; without slope rules the graph is cyclic. */
private def longestOpenHike(graph: Graph, start: Position, goal: Position): Option[Int] =
  val junctions = (graph.edges.keySet + start + goal).toVector
  val indexByPosition = junctions.zipWithIndex.toMap
  val corridors = junctions.map { junction =>
    graph.edges.getOrElse(junction, Seq.empty)
      .flatMap(edge => indexByPosition.get(edge.to).map(to => Corridor(to, edge.distance)))
  }
  for
    startIndex <- indexByPosition.get(start)
    goalIndex <- indexByPosition.get(goal)
    answer <-
      exploreSimplePaths(corridors, goalIndex, startIndex, Array.fill(junctions.size)(false))
  yield answer
end longestOpenHike

/** Exhaustive depth-first search over junction indices, backtracking through the visited flags.
  *
  * Every corridor joins two junctions and its interior tiles have degree two, so a hike never
  * re-enters a junction it already left; marking junctions is enough to forbid revisiting tiles.
  */
private def exploreSimplePaths(
    corridors: Vector[Seq[Corridor]],
    goal: Int,
    current: Int,
    visited: Array[Boolean],
): Option[Int] =
  if current == goal then Some(0)
  else
    visited(current) = true
    val best = corridors(current).foldLeft(Option.empty[Int]) { (bestSoFar, corridor) =>
      val candidate =
        if visited(corridor.to) then None
        else exploreSimplePaths(corridors, goal, corridor.to, visited).map(_ + corridor.distance)
      maxHike(bestSoFar, candidate)
    }
    visited(current) = false
    best
end exploreSimplePaths

/** Keep the larger of two optional distances, treating None as no route. */
private def maxHike(left: Option[Int], right: Option[Int]): Option[Int] = (left, right) match
  case (Some(a), Some(b)) => Some(math.max(a, b))
  case (some, None)       => some
  case (None, some)       => some
