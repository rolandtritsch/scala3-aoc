package aoc2026.day10

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap

/** Fewest broadcast instructions that settle every robot of a region, `None` when some robot can no
  * longer be brought into a shelter.
  *
  * A robot only ever moves inside its own gadget, so a joint state is the tuple of the robots' cell
  * indices. Instructions cost one each and the heuristic — the largest number of instructions any
  * single robot still needs inside its own gadget — never overestimates, so an A* search finds the
  * fewest instructions without enumerating the full product of the robots' positions.
  */
def fewestBroadcastInstructions(gadgets: Vector[Gadget]): Option[Long] =
  @tailrec
  def popFrontier(
      frontier: TreeMap[Int, Set[Vector[Int]]]
  ): Option[(Int, Vector[Int], TreeMap[Int, Set[Vector[Int]]])] = frontier.headOption match
    case None                  => None
    case Some((cost, pending)) => pending.headOption match
        case None        => popFrontier(frontier - cost)
        case Some(state) =>
          val remaining = pending - state
          val rest =
            if remaining.isEmpty then frontier - cost else frontier.updated(cost, remaining)
          Some((cost, state, rest))
  end popFrontier

  @tailrec
  def loop(reached: Map[Vector[Int], Int], frontier: TreeMap[Int, Set[Vector[Int]]]): Option[Long] =
    popFrontier(frontier) match
      case None                      => None
      case Some((cost, state, rest)) =>
        val remaining = remainingInstructions(gadgets, state)
        reached.get(state) match
          case Some(spent) if !remaining.contains(cost - spent) => loop(reached, rest)
          case Some(_) if remaining.contains(0)                 => Some(cost.toLong)
          case Some(spent)                                      =>
            val expanded = allInstructions
              .foldLeft((reached, rest)) { case ((known, queue), instruction) =>
                val next = gadgets.zip(state)
                  .map((gadget, cell) => gadget.transitions(instruction)(cell))
                remainingInstructions(gadgets, next) match
                  case None           => (known, queue)
                  case Some(estimate) =>
                    val nextSpent = spent + 1
                    if known.get(next).exists(_ <= nextSpent) then (known, queue)
                    else
                      val nextCost = nextSpent + estimate
                      val queued = queue.updatedWith(nextCost) {
                        case Some(states) => Some(states + next)
                        case None         => Some(Set(next))
                      }
                      (known.updated(next, nextSpent), queued)
              }
            loop(expanded._1, expanded._2)
          case None => loop(reached, rest)
  end loop

  val start = Vector.fill(gadgets.length)(0)
  remainingInstructions(gadgets, start)
    .flatMap(estimate => loop(Map(start -> 0), TreeMap(estimate -> Set(start))))
end fewestBroadcastInstructions

/** Largest number of instructions any single robot still needs; `None` when one of them can no
  * longer reach a shelter at all.
  */
private def remainingInstructions(gadgets: Vector[Gadget], state: Vector[Int]): Option[Int] =
  gadgets.zip(state).foldLeft[Option[Int]](Some(0)) { case (worst, (gadget, cell)) =>
    for
      longest <- worst
      remaining <- gadget.distances(cell)
    yield math.max(longest, remaining)
  }
end remainingInstructions
