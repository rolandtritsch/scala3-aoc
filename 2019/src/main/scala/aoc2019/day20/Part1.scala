package aoc2019.day20

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** Minimum steps from AA to ZZ using portals.
  *
  * Uses BFS over (x, y) positions, treating portal teleportation as a single step that moves from
  * one side of a portal pair to the other.
  */
def part1(maze: Maze): Int =

  val Maze(grid, start, end, portals) = maze
  val height = grid.length
  val width = grid.head.length

  // Build a reverse lookup: portal position -> position of the other side
  val portalMap: Map[Pos, Pos] = portals.values.flatMap((a, b) => Seq(a -> b, b -> a)).toMap

  val dirs = Seq((0, -1), (0, 1), (-1, 0), (1, 0))

  @tailrec
  def bfs(visited: Set[Pos], queue: Queue[(Pos, Int)]): Int =
    if queue.isEmpty then Int.MaxValue
    else
      val ((pos, dist), rest) = queue.dequeue

      if pos == end then dist
      else if visited.contains(pos) then bfs(visited, rest)
      else
        val newVisited = visited + pos

        // Adjacent walkable tiles
        val neighbors = dirs.flatMap { (dx, dy) =>
          val nx = pos.x + dx
          val ny = pos.y + dy
          if nx >= 0 && nx < width && ny >= 0 && ny < height && grid(ny)(nx) == '.' then
            Seq(Pos(nx, ny))
          else Seq.empty
        }

        // Portal teleport (if at a portal)
        val teleport = portalMap.get(pos).toSeq

        val nextQueue = (neighbors ++ teleport).filterNot(newVisited.contains)
          .foldLeft(rest)((q, next) => q.enqueue((next, dist + 1)))

        bfs(newVisited, nextQueue)
      end if
    end if
  end bfs

  bfs(Set.empty, Queue((start, 0)))
end part1
