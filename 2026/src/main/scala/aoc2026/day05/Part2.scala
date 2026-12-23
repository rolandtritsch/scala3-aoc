package aoc2026.day05

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** Largest value a four-digit microwave screen can display. */
private val maxDisplayed: Long = 9999L

/** Sum every distinct value reachable from 0 with any number of button presses.
  *
  * The screen holds at most four digits, so a press whose result would exceed four digits leaves
  * the displayed value unchanged.
  */
def part2(buttons: Seq[Button]): Long =
  @tailrec
  def loop(pending: Queue[Long], seen: Set[Long]): Set[Long] = pending.dequeueOption match
    case None                => seen
    case Some((value, rest)) =>
      val (nextPending, nextSeen) = buttons
        .foldLeft((rest, seen)) { case ((queue, visited), button) =>
          val result = pressLimited(button, value)
          if visited.contains(result) then (queue, visited)
          else (queue.enqueue(result), visited + result)
        }
      loop(nextPending, nextSeen)
  end loop

  loop(Queue(0L), Set(0L)).sum
end part2

/** Press a button, keeping the current value when the result would exceed four digits. */
private def pressLimited(button: Button, value: Long): Long =
  val result = press(button, value)
  if result >= 0L && result <= maxDisplayed then result else value
