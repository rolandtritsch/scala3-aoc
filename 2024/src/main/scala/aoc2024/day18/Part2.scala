package aoc2024.day18

import scala.annotation.tailrec

/** Coordinates of the first byte whose fall makes the exit unreachable from the start. */
def part2(space: MemorySpace): Option[Position] =
  if shortestPath(space, space.bytes.length).isDefined then None
  else searchBlocking(space, 0, space.bytes.length).flatMap(count => space.bytes.lift(count - 1))

/** Binary search for the smallest prefix `high` that blocks the exit, given `low` is still open. */
@tailrec
private def searchBlocking(space: MemorySpace, low: Int, high: Int): Option[Int] =
  if low + 1 == high then Some(high)
  else
    val mid = (low + high) / 2
    if shortestPath(space, mid).isDefined then searchBlocking(space, mid, high)
    else searchBlocking(space, low, mid)
end searchBlocking
