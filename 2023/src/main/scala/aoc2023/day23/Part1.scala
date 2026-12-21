package aoc2023.day23

/** Number of steps in the longest hike from start to goal, respecting slopes. */
def part1(trailMap: TrailMap): Option[Int] =
  longestHike(buildGraph(trailMap, respectSlopes = true), trailMap.start, trailMap.goal)

/** Longest corridor distance from start to goal; slopes make this graph acyclic. */
private def longestHike(graph: Graph, start: Position, goal: Position): Option[Int] =
  search(graph, goal, start, Set.empty, Map.empty)._1

/** Memoized longest-path search, returning the answer and the updated memo table. */
private def search(
    graph: Graph,
    goal: Position,
    current: Position,
    visiting: Set[Position],
    memo: Map[Position, Option[Int]],
): (Option[Int], Map[Position, Option[Int]]) =
  if current == goal then (Some(0), memo)
  else
    memo.get(current) match
      case Some(cached) => (cached, memo)
      case None         =>
        if visiting.contains(current) then (None, memo)
        else
          val nextVisiting = visiting + current
          val (best, updatedMemo) = graph.edges.getOrElse(current, Seq.empty)
            .foldLeft((Option.empty[Int], memo)) {
              case ((bestSoFar, accMemo), Edge(to, distance)) =>
                val (remaining, nextMemo) = search(graph, goal, to, nextVisiting, accMemo)
                val candidate = remaining.map(_ + distance)
                (maxOption(bestSoFar, candidate), nextMemo)
            }
          (best, updatedMemo.updated(current, best))
end search

/** Keep the larger of two optional distances, treating None as no route. */
private def maxOption(left: Option[Int], right: Option[Int]): Option[Int] = (left, right) match
  case (Some(a), Some(b)) => Some(math.max(a, b))
  case (some, None)       => some
  case (None, some)       => some
