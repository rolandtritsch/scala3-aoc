package aoc2019.day15

import scala.annotation.tailrec
import scala.collection.immutable.Queue

enum Tile:
  case Wall
  case Open
  case Oxygen

case class Pos(x: Int, y: Int)

private val North = 1L
private val South = 2L
private val West = 3L
private val East = 4L

private def opposite(dir: Long): Long = dir match
  case 1L => 2L
  case 2L => 1L
  case 3L => 4L
  case 4L => 3L

private val directions = Seq(North, South, West, East)

private val dirToDelta: Map[Long, (Int, Int)] = Map(
  North -> (0, -1),
  South -> (0, 1),
  West -> (-1, 0),
  East -> (1, 0),
)

def part1(input: Input): Long =
  val program = input.program
  val initialState = VMState.initial(program)

  @tailrec
  def explore(
      state: VMState,
      pos: Pos,
      dist: Int,
      oxygenPos: Option[Pos],
      distances: Map[Pos, Int],
      walls: Set[Pos],
  ): (Option[Pos], Map[Pos, Int], Set[Pos]) =
    // Try each direction
    val dirsToTry = directions.filter { dir =>
      val (dx, dy) = dirToDelta(dir)
      val next = Pos(pos.x + dx, pos.y + dy)
      !distances.contains(next) && !walls.contains(next)
    }

    if dirsToTry.isEmpty then
      // No unexplored directions from here -- backtrack
      (oxygenPos, distances, walls)
    else
      var curState = state
      var curOxygenPos = oxygenPos
      var curDistances = distances + (pos -> dist)
      var curWalls = walls

      for dir <- dirsToTry do
        val (dx, dy) = dirToDelta(dir)
        val nextPos = Pos(pos.x + dx, pos.y + dy)

        // Send movement command
        val (s1, output1) = resume(curState, Seq(dir))
        curState = s1

        output1 match
          case Some(0L) =>
            // Hit a wall
            curWalls = curWalls + nextPos
          case Some(status) =>
            // Moved (1 = open, 2 = oxygen)
            val newDist = dist + 1
            curDistances = curDistances + (nextPos -> newDist)
            if status == 2L then curOxygenPos = Some(nextPos)

            // Recursively explore from this new position
            val (oPos, newDistances, newWalls) =
              explore(curState, nextPos, newDist, curOxygenPos, curDistances, curWalls)
            curDistances = newDistances
            curWalls = newWalls
            if oPos.isDefined then curOxygenPos = oPos

            // Backtrack: move back to original position
            val (s2, _) = resume(curState, Seq(opposite(dir)))
            curState = s2
          case None =>
            () // No output (shouldn't happen in practice)

      (curOxygenPos, curDistances, curWalls)

  val (oxygenPos, distances, _) = explore(initialState, Pos(0, 0), 0, None, Map.empty, Set.empty)

  // BFS to find shortest path from start to oxygen
  oxygenPos match
    case Some(oxy) =>
      shortestPath(Pos(0, 0), oxy, distances.keySet ++ (distances.keySet.map(p => Pos(p.x, p.y))))
    case None => -1L

private def shortestPath(start: Pos, target: Pos, openTiles: Set[Pos]): Long =
  @tailrec
  def bfs(queue: Queue[(Pos, Long)], visited: Set[Pos]): Long =
    if queue.isEmpty then -1L
    else
      val ((pos, dist), rest) = queue.dequeue
      if pos == target then dist
      else if visited.contains(pos) then bfs(rest, visited)
      else
        val newVisited = visited + pos
        val neighbors = directions.flatMap { dir =>
          val (dx, dy) = dirToDelta(dir)
          val next = Pos(pos.x + dx, pos.y + dy)
          if openTiles.contains(next) then Some((next, dist + 1)) else None
        }
        bfs(rest.enqueueAll(neighbors), newVisited)

  bfs(Queue((start, 0L)), Set.empty)
end part1