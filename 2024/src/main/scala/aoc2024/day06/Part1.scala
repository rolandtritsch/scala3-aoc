package aoc2024.day06

import scala.annotation.tailrec

/** Count distinct positions the guard visits before leaving the mapped area. */
def part1(lab: Lab): Int =
  val start = lab.guard
  walk(lab, start, Set(start.position), Set(start))

/** Simulate patrol steps, tracking visited positions and previously seen states. */
@tailrec
private def walk(lab: Lab, guard: Guard, visited: Set[Position], seenStates: Set[Guard]): Int =
  val ahead = step(guard.position, guard.direction)
  if !inBounds(lab, ahead) then visited.size
  else if isOpen(lab, ahead) then
    val moved = Guard(ahead, guard.direction)
    if seenStates.contains(moved) then (visited + ahead).size
    else walk(lab, moved, visited + ahead, seenStates + moved)
  else
    val turned = Guard(guard.position, turnRight(guard.direction))
    if seenStates.contains(turned) then visited.size
    else walk(lab, turned, visited, seenStates + turned)
end walk
