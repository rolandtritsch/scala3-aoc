package aoc2026.day10

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** Cardinal movement offsets. */
private val offsets: Vector[(Int, Int)] = Vector((1, 0), (-1, 0), (0, 1), (0, -1))

/** Whether a robot may walk onto a tile. */
private def passable(tile: Tile): Boolean = tile match
  case Tile.Crystal                          => false
  case Tile.Path | Tile.Robot | Tile.Shelter => true

/** Whether a position lies inside the region's grid. */
private def inside(region: Region, position: Position): Boolean = position.row >= 0 &&
  position.row < region.tiles.length && position.column >= 0 &&
  position.column < region.tiles(position.row).length

/** Shortest step distance from one start position to every reachable cell. */
def distancesFrom(region: Region, start: Position): Map[Position, Int] =
  @tailrec
  def loop(queue: Queue[(Position, Int)], visited: Map[Position, Int]): Map[Position, Int] =
    queue.dequeueOption match
      case None                               => visited
      case Some(((position, distance), rest)) =>
        val neighbours = offsets.map((dr, dc) => Position(position.row + dr, position.column + dc))
          .filter(next =>
            inside(region, next) && passable(region.tiles(next.row)(next.column)) &&
              !visited.contains(next)
          )
        val (nextQueue, nextVisited) = neighbours
          .foldLeft((rest, visited)) { case ((accQueue, accVisited), next) =>
            (accQueue.enqueue((next, distance + 1)), accVisited.updated(next, distance + 1))
          }
        loop(nextQueue, nextVisited)
  end loop

  if inside(region, start) && passable(region.tiles(start.row)(start.column)) then
    loop(Queue((start, 0)), Map(start -> 0))
  else Map.empty
end distancesFrom

/** Shortest-path distance from each robot to each shelter, `None` when unreachable. */
def distanceMatrix(region: Region): Vector[Vector[Option[Int]]] = region.robots.map { robot =>
  val reachable = distancesFrom(region, robot)
  region.shelters.map(reachable.get)
}
