package aoc2018.day07

import scala.annotation.tailrec

/** @return
  *   the completion order, choosing the alphabetically first step whenever several are ready.
  */
def part1(dependencies: Seq[Dependency]): String =
  val steps = dependencies.foldLeft(Set.empty[Step])((acc, dep) => acc + dep.before + dep.after)
  val prerequisites = dependencies.groupMap(_.after)(_.before).view.mapValues(_.toSet).toMap
  val dependents = dependencies.groupMap(_.before)(_.after).view.mapValues(_.toSet).toMap
  // Every step is present here, so `pending(step)` is total for any step.
  val pending = steps.map(step => step -> prerequisites.getOrElse(step, Set.empty).size).toMap
  val ready = steps.filter(pending(_) == 0)

  @tailrec
  def complete(available: Set[Step], remaining: Map[Step, Int], done: List[Step]): String =
    if available.isEmpty then done.reverseIterator.map(stepName).mkString
    else
      val next = available.min
      val (nextAvailable, nextRemaining) = dependents.getOrElse(next, Set.empty)
        .foldLeft((available - next, remaining)) { case ((avail, counts), dependent) =>
          val count = counts(dependent) - 1
          val avail2 = if count == 0 then avail + dependent else avail
          (avail2, counts.updated(dependent, count))
        }
      complete(nextAvailable, nextRemaining, next :: done)
  end complete

  complete(ready, pending, List.empty)
end part1
