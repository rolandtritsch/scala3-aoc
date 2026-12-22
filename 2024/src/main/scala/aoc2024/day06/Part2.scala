package aoc2024.day06

import scala.annotation.tailrec

/** Count open positions, other than the start, where one new obstacle traps the guard. */
def part2(lab: Lab): Int = visitedPositions(lab, lab.guard).filterNot(_ == lab.guard.position)
  .count(position => loops(lab, lab.guard, position))

/** Every position the guard occupies on the unmodified map, including the start. */
private def visitedPositions(lab: Lab, start: Guard): Set[Position] =
  collectPositions(lab, start, Set(start.position), Set(start))

/** Simulate patrol steps, gathering the positions visited until exit or a repeated state. */
@tailrec
private def collectPositions(
    lab: Lab,
    guard: Guard,
    visited: Set[Position],
    seenStates: Set[Guard],
): Set[Position] =
  val ahead = step(guard.position, guard.direction)
  if !inBounds(lab, ahead) then visited
  else if isOpen(lab, ahead) then
    val moved = Guard(ahead, guard.direction)
    if seenStates.contains(moved) then visited + ahead
    else collectPositions(lab, moved, visited + ahead, seenStates + moved)
  else
    val turned = Guard(guard.position, turnRight(guard.direction))
    if seenStates.contains(turned) then visited
    else collectPositions(lab, turned, visited, seenStates + turned)
end collectPositions

/** Whether the guard loops forever once `obstacle` blocks one more map cell. */
private def loops(lab: Lab, start: Guard, obstacle: Position): Boolean =
  patrol(lab, start, obstacle, Set(start))

/** Simulate the patrol with an extra obstacle, detecting a repeated guard state. */
@tailrec
private def patrol(lab: Lab, guard: Guard, obstacle: Position, seenStates: Set[Guard]): Boolean =
  val ahead = step(guard.position, guard.direction)
  if !inBounds(lab, ahead) then false
  else if isOpen(lab, ahead) && ahead != obstacle then
    val moved = Guard(ahead, guard.direction)
    if seenStates.contains(moved) then true else patrol(lab, moved, obstacle, seenStates + moved)
  else
    val turned = Guard(guard.position, turnRight(guard.direction))
    if seenStates.contains(turned) then true else patrol(lab, turned, obstacle, seenStates + turned)
end patrol
