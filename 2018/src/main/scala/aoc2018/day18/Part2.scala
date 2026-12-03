package aoc2018.day18

import scala.annotation.tailrec

/** The total resource value after one billion minutes: wooded acres multiplied by lumberyard acres,
  * found by detecting the cycle of repeating states rather than simulating every minute.
  */
def part2(area: Area): Int =
  val after = finalState(area, 1000000000)
  after.count(Cell.Trees) * after.count(Cell.Lumberyard)

private def finalState(initial: Area, target: Int): Area =
  loop(0, initial, Map(initial -> 0), Vector(initial), target)

@tailrec
private def loop(
    minute: Int,
    current: Area,
    seen: Map[Area, Int],
    history: Vector[Area],
    target: Int,
): Area =
  if minute == target then current
  else
    val nextArea = next(current)
    val nextMinute = minute + 1
    seen.get(nextArea) match
      case Some(firstSeen) =>
        val cycleLength = nextMinute - firstSeen
        history(firstSeen + (target - firstSeen) % cycleLength)
      case None =>
        loop(nextMinute, nextArea, seen.updated(nextArea, nextMinute), history :+ nextArea, target)
end loop
