package aoc2019.day15

import scala.annotation.tailrec

/** Compute the shortest path distance from (0, 0) to the target position using BFS. */
private def shortestPath(map: AreaMap, target: Pos): Option[Int] =
  @tailrec
  def bfs(frontier: Seq[Pos], visited: Set[Pos], distance: Int): Option[Int] =
    if frontier.isEmpty then None
    else if frontier.contains(target) then Some(distance)
    else
      val nextFrontier = frontier.flatMap { pos =>
        Seq(pos.north, pos.south, pos.west, pos.east).filter { nextPos =>
          !visited.contains(nextPos) && map(nextPos) != Tile.Wall && map(nextPos) != Tile.Unknown
        }
      }.distinct
      bfs(nextFrontier, visited ++ frontier, distance + 1)
  end bfs

  bfs(Seq(Pos(0, 0)), Set(Pos(0, 0)), 0)
end shortestPath

def part1(input: Input): Long =
  val initialState = VMState.initial(input.program)
  val initialMap = AreaMap.empty.updated(Pos(0, 0), Tile.Open)

  val (_, finalMap, oxygenPos) = explore(initialState, Pos(0, 0), initialMap, None)

  oxygenPos match
    case Some(pos) => shortestPath(finalMap, pos) match
        case Some(dist) => dist.toLong
        case None       => -1L
    case None => -1L
end part1
