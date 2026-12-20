package aoc2019.day20

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** Minimum steps from AA at level 0 to ZZ at level 0 in the recursive donut maze.
  *
  * Portals on the outer edge of the donut decrease the level; portals on the inner edge increase
  * it. AA and ZZ are only accessible at level 0.
  */
def part2(maze: Maze): Int =

  val Maze(grid, start, end, portals) = maze
  val height = grid.length
  val width = grid.head.length

  // Determine which portal position is "outer" (closer to outer edge of the grid)
  // and which is "inner" (closer to the hole / inner passage).
  def distToEdge(pos: Pos): Int =
    val Pos(x, y) = pos
    math.min(math.min(x, y), math.min(width - 1 - x, height - 1 - y))

  // For each portal pair, classify one as outer and one as inner
  case class PortalPair(label: String, outer: Pos, inner: Pos)
  val portalPairs: Map[Pos, PortalPair] = portals.flatMap { entry =>
    val (label, (posA, posB)) = entry
    val (outer, inner) = if distToEdge(posA) < distToEdge(posB) then (posA, posB) else (posB, posA)
    val pair = PortalPair(label, outer, inner)
    Seq(outer -> pair, inner -> pair)
  }.toMap

  val dirs = Seq((0, -1), (0, 1), (-1, 0), (1, 0))

  case class State(pos: Pos, level: Int)

  @tailrec
  def bfs(visited: Set[State], queue: Queue[(State, Int)]): Int =
    if queue.isEmpty then Int.MaxValue
    else
      val ((state, dist), rest) = queue.dequeue

      if state.pos == end && state.level == 0 then dist
      else if visited.contains(state) then bfs(visited, rest)
      else
        val newVisited = visited + state
        val State(pos, level) = state

        // Adjacent walkable tiles (same level)
        val walkNeighbors = dirs.flatMap { (dx, dy) =>
          val nx = pos.x + dx
          val ny = pos.y + dy
          if nx >= 0 && nx < width && ny >= 0 && ny < height && grid(ny)(nx) == '.' then
            Seq(State(Pos(nx, ny), level))
          else Seq.empty
        }

        // Portal teleport (changes level)
        val portalMoves = portalPairs.get(pos).flatMap { pair =>
          if pair.label == "AA" || pair.label == "ZZ" then
            // AA and ZZ are not traversable portals; they only mark start/end at level 0
            None
          else if pos == pair.outer && level > 0 then
            // Outer portal: go inward to the paired inner position, level decreases
            Some(State(pair.inner, level - 1))
          else Option.when(pos == pair.inner)(State(pair.outer, level + 1))
        }.toSeq

        val nextQueue = (walkNeighbors ++ portalMoves).filterNot(newVisited.contains)
          .foldLeft(rest)((q, next) => q.enqueue((next, dist + 1)))

        bfs(newVisited, nextQueue)
      end if
    end if
  end bfs

  bfs(Set.empty, Queue((State(start, 0), 0)))
end part2
