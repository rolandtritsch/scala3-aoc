package aoc2024.day18

import scala.annotation.tailrec

/** Shortest path length after the first `fallenCount` bytes corrupt their positions. */
def shortestPath(space: MemorySpace, fallenCount: Int): Option[Int] =
  val blocked = space.bytes.take(fallenCount).toSet
  val start = Position(0, 0)
  if blocked.contains(start) then None else search(space, blocked, Seq(start), Set(start), 0)

/** Breadth-first search returning the first level that reaches the exit, if any. */
@tailrec
private def search(
    space: MemorySpace,
    blocked: Set[Position],
    frontier: Seq[Position],
    visited: Set[Position],
    steps: Int,
): Option[Int] =
  val exit = Position(space.size - 1, space.size - 1)
  if frontier.isEmpty then None
  else if frontier.contains(exit) then Some(steps)
  else
    val next = frontier.flatMap(position => neighbors(space, position))
      .filter(position => !blocked.contains(position) && !visited.contains(position)).distinct
    search(space, blocked, next, visited ++ next, steps + 1)
end search

/** The in-bounds orthogonal neighbors of a position. */
private def neighbors(space: MemorySpace, position: Position): Seq[Position] =
  val candidates = Seq(
    Position(position.x - 1, position.y),
    Position(position.x + 1, position.y),
    Position(position.x, position.y - 1),
    Position(position.x, position.y + 1),
  )
  candidates.filter(candidate => inBounds(space, candidate))
end neighbors

/** Whether a position lies inside the memory space. */
private def inBounds(space: MemorySpace, position: Position): Boolean = position.x >= 0 &&
  position.x < space.size && position.y >= 0 && position.y < space.size
