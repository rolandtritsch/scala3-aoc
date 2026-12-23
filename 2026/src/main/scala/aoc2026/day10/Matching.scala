package aoc2026.day10

import scala.annotation.tailrec

/** Minimum total instructions to assign every robot to a distinct reachable shelter. */
def minimumInstructions(region: Region): Option[Long] = minimumAssignment(distanceMatrix(region))

/** Minimum-cost perfect matching of the robots to the shelters, or `None` if none exists. */
private def minimumAssignment(costs: Vector[Vector[Option[Int]]]): Option[Long] =
  val robotCount = costs.length
  if costs.exists(_.length != robotCount) || robotCount > 30 then None
  else
    // Bitmask DP over the set of shelters already taken, one robot at a time; the
    // input regions are small enough that tracking reachable masks stays cheap.
    @tailrec
    def loop(robot: Int, best: Map[Int, Long]): Map[Int, Long] =
      if robot == robotCount then best
      else
        val next = best.foldLeft(Map.empty[Int, Long]) { case (acc, (mask, total)) =>
          costs(robot).zipWithIndex.foldLeft(acc) { case (inner, (cost, shelter)) =>
            if (mask & (1 << shelter)) != 0 then inner
            else
              cost match
                case None        => inner
                case Some(value) =>
                  val nextMask = mask | (1 << shelter)
                  val candidate = total + value.toLong
                  inner.updated(
                    nextMask,
                    inner.get(nextMask).fold(candidate)(existing => math.min(existing, candidate)),
                  )
          }
        }
        loop(robot + 1, next)
    end loop

    loop(0, Map(0 -> 0L)).get((1 << robotCount) - 1)
end minimumAssignment
