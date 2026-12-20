package aoc2019.day15

import scala.annotation.tailrec

/** A 2D coordinate on the repair droid's map. */
final case class Pos(x: Int, y: Int):
  def north: Pos = Pos(x, y - 1)
  def south: Pos = Pos(x, y + 1)
  def west: Pos = Pos(x - 1, y)
  def east: Pos = Pos(x + 1, y)
end Pos

/** Movement command for the repair droid. */
enum Direction(val command: Long):
  case North extends Direction(1L)
  case South extends Direction(2L)
  case West extends Direction(3L)
  case East extends Direction(4L)
end Direction

/** Status code from the repair droid. */
enum Status(val code: Long):
  case Wall extends Status(0L)
  case Moved extends Status(1L)
  case Oxygen extends Status(2L)
end Status

/** Tile type on the explored map. */
enum Tile:
  case Unknown
  case Wall
  case Open
  case Oxygen
end Tile

/** The map of the area around the repair droid. */
final case class AreaMap(tiles: scala.collection.immutable.Map[Pos, Tile]):

  def updated(pos: Pos, tile: Tile): AreaMap = AreaMap(tiles + (pos -> tile))

  def apply(pos: Pos): Tile = tiles.getOrElse(pos, Tile.Unknown)

end AreaMap

object AreaMap:
  val empty: AreaMap = AreaMap(scala.collection.immutable.Map.empty)
end AreaMap

/** Move in the given direction and return the new state and status. */
private def move(state: VMState, dir: Direction): (VMState, Status) =
  val (newState, maybeOutput) = resume(state, Seq(dir.command))
  val statusCode = maybeOutput.getOrElse(-1L)
  val status = statusCode match
    case 0L => Status.Wall
    case 1L => Status.Moved
    case 2L => Status.Oxygen
    case _  => Status.Wall // should not happen
  (newState, status)
end move

/** The reverse direction for backtracking. */
private def reverse(dir: Direction): Direction = dir match
  case Direction.North => Direction.South
  case Direction.South => Direction.North
  case Direction.West  => Direction.East
  case Direction.East  => Direction.West

/** Explore the maze using DFS, mapping all reachable tiles.
  *
  * @return
  *   (final map, position of oxygen system)
  */
private def explore(
    state: VMState,
    pos: Pos,
    map: AreaMap,
    oxygenPos: Option[Pos],
): (VMState, AreaMap, Option[Pos]) =
  val directions = Seq(Direction.North, Direction.South, Direction.West, Direction.East)

  @tailrec
  def exploreNeighbors(
      currentState: VMState,
      currentMap: AreaMap,
      currentOxygen: Option[Pos],
      remainingDirs: Seq[Direction],
  ): (VMState, AreaMap, Option[Pos]) = remainingDirs match
    case Seq()       => (currentState, currentMap, currentOxygen)
    case dir +: rest =>
      val neighborPos = dir match
        case Direction.North => pos.north
        case Direction.South => pos.south
        case Direction.West  => pos.west
        case Direction.East  => pos.east

      currentMap(neighborPos) match
        case Tile.Unknown =>
          val (newState, status) = move(currentState, dir)
          status match
            case Status.Wall => exploreNeighbors(
                newState,
                currentMap.updated(neighborPos, Tile.Wall),
                currentOxygen,
                rest,
              )
            case Status.Moved =>
              val updatedMap = currentMap.updated(neighborPos, Tile.Open)
              val (s, m, o) = explore(newState, neighborPos, updatedMap, currentOxygen)
              // Backtrack
              val (backState, _) = move(s, reverse(dir))
              exploreNeighbors(backState, m, o, rest)
            case Status.Oxygen =>
              val updatedMap = currentMap.updated(neighborPos, Tile.Oxygen)
              val newOxygen = currentOxygen.orElse(Some(neighborPos))
              val (s, m, o) = explore(newState, neighborPos, updatedMap, newOxygen)
              // Backtrack
              val (backState, _) = move(s, reverse(dir))
              exploreNeighbors(backState, m, o, rest)
        case _ => exploreNeighbors(currentState, currentMap, currentOxygen, rest)
  end exploreNeighbors

  exploreNeighbors(state, map, oxygenPos, directions)
end explore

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
