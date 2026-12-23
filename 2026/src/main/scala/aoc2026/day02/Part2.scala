package aoc2026.day02

/** State while rearranging the program: current color, unused instructions, distance so far. */
private case class PlanState(color: WaypointColor, counts: Map[WaypointColor, Int], distance: Long)

/** Rearrange the program greedily, always choosing the remaining color farthest from the current
  * waypoint.
  */
def part2(program: Seq[WaypointColor]): Long =
  val initialCounts = program.foldLeft(Map.empty[WaypointColor, Int]) { (counts, color) =>
    counts.updated(color, counts.getOrElse(color, 0) + 1)
  }
  val initial = PlanState(WaypointColor.Red, initialCounts, 0L)
  (1 to program.length).foldLeft(initial)((state, _) => step(state)).distance
end part2

/** Take the remaining instruction that travels farthest from the current waypoint. */
private def step(state: PlanState): PlanState =
  val candidates = WaypointColor.values.filter(color => state.counts.getOrElse(color, 0) > 0)
  val best = candidates.maxBy(color => distanceToNext(state.color, color))
  val travelled = distanceToNext(state.color, best)
  val remaining = state.counts.updatedWith(best)(count => count.map(_ - 1).filter(_ > 0))
  PlanState(best, remaining, state.distance + travelled)
end step
