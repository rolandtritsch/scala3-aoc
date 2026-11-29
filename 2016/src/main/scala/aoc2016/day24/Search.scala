package aoc2016.day24

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** The fewest steps from `start` to `target` across open cells, or `None` when unreachable. */
private[day24] def shortestPath(input: Input, start: Coordinate, target: Coordinate): Option[Int] =
  search(input, Queue((start, 0)), Set(start), target)

/** Breadth-first search, so the first time the target is dequeued its distance is minimal. */
@tailrec
private def search(
    input: Input,
    queue: Queue[(Coordinate, Int)],
    visited: Set[Coordinate],
    target: Coordinate,
): Option[Int] = queue.dequeueOption match
  case None                             => None
  case Some(((cell, steps), remaining)) =>
    if cell == target then Some(steps)
    else
      val next = neighbours(input, cell).filterNot(visited)
      search(input, remaining.enqueueAll(next.map(_ -> (steps + 1))), visited ++ next, target)
end search

/** The four orthogonal neighbours of a cell that are open passages. */
private def neighbours(input: Input, cell: Coordinate): Seq[Coordinate] = Seq(
  Coordinate(cell.row - 1, cell.column),
  Coordinate(cell.row + 1, cell.column),
  Coordinate(cell.row, cell.column - 1),
  Coordinate(cell.row, cell.column + 1),
).filter(candidate => isOpen(input, candidate))
end neighbours

/** A cell is open when it lies inside the rectangular grid and is not a wall. */
private def isOpen(input: Input, cell: Coordinate): Boolean = input.cells.lift(cell.row)
  .flatMap(_.lift(cell.column)).contains(Cell.Open)
