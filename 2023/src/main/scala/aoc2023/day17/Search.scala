package aoc2023.day17

import scala.annotation.tailrec
import scala.collection.mutable

/** Dequeue the lowest heat loss first, so Dijkstra settles crucibles in cost order. */
given Ordering[SearchEntry] = Ordering.by[SearchEntry, Int](_.heatLoss).reverse

/** Least heat loss of moving the crucible from the top-left to the bottom-right block. */
def leastHeatLoss(heatMap: HeatMap, rules: CrucibleRules): Option[Int] =
  if goalPosition(heatMap) == Position(0, 0) then Some(0)
  else
    // A mutable priority queue is the Dijkstra frontier; only the immutable best-cost map
    // records settled distances.
    val pending = mutable.PriorityQueue.empty[SearchEntry]
    val seeded = startingEntries(heatMap)
      .foldLeft(Map.empty[Crucible, Int]) { case (acc, (crucible, loss)) =>
        pending.enqueue(SearchEntry(loss, crucible))
        acc.updated(crucible, loss)
      }
    dijkstra(heatMap, goalPosition(heatMap), rules, pending, seeded)
end leastHeatLoss

/** Expand crucibles in increasing heat-loss order; the first goal dequeued is optimal. */
@tailrec
private def dijkstra(
    heatMap: HeatMap,
    goal: Position,
    rules: CrucibleRules,
    pending: mutable.PriorityQueue[SearchEntry],
    best: Map[Crucible, Int],
): Option[Int] =
  if pending.isEmpty then None
  else
    val SearchEntry(heatLoss, crucible) = pending.dequeue()
    if best.get(crucible).exists(_ < heatLoss) then dijkstra(heatMap, goal, rules, pending, best)
    else if crucible.position == goal && crucible.straightSteps >= rules.minStraightSteps then
      Some(heatLoss)
    else
      val relaxed = nextCrucibles(heatMap, rules, crucible)
        .foldLeft(best) { case (acc, (next, cost)) =>
          val candidate = heatLoss + cost
          if acc.get(next).exists(_ <= candidate) then acc
          else
            pending.enqueue(SearchEntry(candidate, next))
            acc.updated(next, candidate)
        }
      dijkstra(heatMap, goal, rules, pending, relaxed)
end dijkstra
