package aoc2026.day12

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** A square region of rooms summarized for pathfinding.
  *
  * Only boundary ports that connect to at least one other boundary port inside the region are kept
  * as `terminals`; a port whose internal component touches no other boundary port is a dead end and
  * can never lie on a path between two different sides. `distances` holds the shortest path between
  * every ordered pair of connected terminals inside this region.
  */
final case class Region(size: Long, terminals: Seq[Port], distances: Map[Port, Map[Port, Long]])
end Region

/** Summary of one mundane room before any recursive expansion. */
def initialRegion(room: Room, gridSize: Int): Region =
  val distances = doorDistances(room, gridSize)
  val portDistances = distances
    .foldLeft(Map.empty[Port, Map[Port, Long]]) { case (acc, ((from, to), distance)) =>
      val fromPort = Port(from, 0L)
      val toPort = Port(to, 0L)
      acc
        .updated(fromPort, acc.getOrElse(fromPort, Map.empty[Port, Long]).updated(toPort, distance))
    }
  val terminals = portDistances.keys.toSeq.sortBy(port => (port.side.ordinal, port.index))
  Region(1L, terminals, portDistances)
end initialRegion

/** Check whether a mundane room cell is open floor. */
private def passable(room: Room, row: Int, column: Int): Boolean = room.mundane.lift(row)
  .flatMap(_.lift(column)).contains(true)

/** Breadth-first distances from one door cell through open floor, staying inside the room. */
private def bfs(
    start: (Int, Int),
    passable: (Int, Int) => Boolean,
    size: Int,
): Map[(Int, Int), Long] =
  @tailrec
  def loop(
      queue: Queue[((Int, Int), Long)],
      visited: Map[(Int, Int), Long],
  ): Map[(Int, Int), Long] = queue.dequeueOption match
    case None                                    => visited
    case Some((((row, column), distance), rest)) =>
      val neighbors =
        Vector((row + 1, column), (row - 1, column), (row, column + 1), (row, column - 1))
          .filter((r, c) => r >= 0 && r < size && c >= 0 && c < size && passable(r, c))
      val (nextQueue, nextVisited) = neighbors
        .foldLeft((rest, visited)) { case ((accQueue, accVisited), cell) =>
          if accVisited.contains(cell) then (accQueue, accVisited)
          else (accQueue.enqueue((cell, distance + 1)), accVisited.updated(cell, distance + 1))
        }
      loop(nextQueue, nextVisited)
  end loop

  if !passable(start._1, start._2) then Map.empty else loop(Queue((start, 0L)), Map(start -> 0L))
end bfs

/** Distances between every connected pair of doorways within one mundane room. */
private def doorDistances(room: Room, gridSize: Int): Map[(Side, Side), Long] =
  val doors = Side.values.toSeq.map(side => (side, doorCell(side, gridSize)))
  doors.foldLeft(Map.empty[(Side, Side), Long]) { case (acc, (side, start)) =>
    val reachable = bfs(start, passable(room, _, _), gridSize)
    doors.foldLeft(acc) { case (inner, (otherSide, otherCell)) =>
      if otherSide == side then inner
      else
        reachable.get(otherCell) match
          case Some(distance) => inner.updated((side, otherSide), distance)
          case None           => inner
    }
  }
end doorDistances

/** The shortest path between any terminal on the left side and any terminal on the right side. */
def shortestLeftToRight(region: Region): Option[Long] =
  val leftPorts = region.terminals.filter(_.side == Side.Left)
  val rightPorts = region.terminals.filter(_.side == Side.Right)
  val candidates =
    for
      left <- leftPorts
      right <- rightPorts
      distance <- region.distances.get(left).flatMap(_.get(right))
    yield distance
  candidates.minOption
end shortestLeftToRight
