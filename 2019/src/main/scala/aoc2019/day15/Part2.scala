package aoc2019.day15

import scala.annotation.tailrec

/** Compute how many minutes it takes oxygen to fill every open tile reachable from `start`. */
private def fillMinutes(map: AreaMap, start: Pos): Option[Int] =
  def isOpen(pos: Pos): Boolean = map(pos) match
    case Tile.Open | Tile.Oxygen  => true
    case Tile.Wall | Tile.Unknown => false

  @tailrec
  def bfs(frontier: Seq[Pos], visited: Set[Pos], minutes: Int): Int =
    val next = frontier.flatMap { pos =>
      Seq(pos.north, pos.south, pos.west, pos.east)
        .filter(nextPos => !visited.contains(nextPos) && isOpen(nextPos))
    }.distinct
    if next.isEmpty then minutes else bfs(next, visited ++ next, minutes + 1)
  end bfs

  Option.when(isOpen(start))(bfs(Seq(start), Set(start), 0))
end fillMinutes

def part2(input: Input): Long =
  val initialState = VMState.initial(input.program)
  val initialMap = AreaMap.empty.updated(Pos(0, 0), Tile.Open)
  val (_, finalMap, oxygenPos) = explore(initialState, Pos(0, 0), initialMap, None)
  oxygenPos.flatMap(pos => fillMinutes(finalMap, pos)).map(_.toLong).getOrElse(-1L)
