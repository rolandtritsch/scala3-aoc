package aoc2026.day10

import scala.annotation.tailrec
import scala.collection.immutable.Queue

import aoc2026.util.AocError

/** One robot's walkable gadget: the cells it can ever reach, where a broadcast instruction takes
  * it, and how many instructions it still needs from each cell to stand in a shelter.
  *
  * Cells are indexed with the robot's own starting cell at index 0, so a region's joint state
  * starts at all zeros.
  */
final case class Gadget(
    cells: Vector[Position],
    transitions: Map[Instruction, Vector[Int]],
    shelters: Set[Int],
    distances: Vector[Option[Int]],
)
end Gadget

/** Build one gadget per robot, rejecting a region whose robots share walkable cells.
  *
  * A region whose robots' gadgets overlap would need broadcast moves to decide what happens when
  * one robot's target cell already holds another robot; every region in the puzzle's input keeps
  * its robots apart, so that case is reported instead of guessed at.
  */
def broadcastGadgets(region: Region, regionNumber: Int): Either[AocError, Vector[Gadget]] =
  val gadgets = region.robots.map(robot => buildGadget(region, robot))
  rejectSharedCells(regionNumber, gadgets).map(_ => gadgets)

/** One robot's gadget, its own starting cell indexed first and the rest in reading order. */
private def buildGadget(region: Region, robot: Position): Gadget =
  val cells = robot +:
    distancesFrom(region, robot).keys.toVector.filter(position => position != robot)
      .sortBy(position => (position.row, position.column))
  val indices = cells.zipWithIndex.toMap
  val transitions = allInstructions.map { instruction =>
    val (rowStep, columnStep) = instructionOffset(instruction)
    instruction -> cells.zipWithIndex.map { (position, index) =>
      indices.getOrElse(Position(position.row + rowStep, position.column + columnStep), index)
    }
  }.toMap
  val shelters = cells.zipWithIndex
    .collect { case (position, index) if region.shelters.contains(position) => index }.toSet
  Gadget(cells, transitions, shelters, shelterDistances(cells.length, shelters, transitions.values))
end buildGadget

/** Fewest instructions from each cell to the nearest shelter, `None` where none is reachable. */
private def shelterDistances(
    cellCount: Int,
    shelters: Set[Int],
    moves: Iterable[Vector[Int]],
): Vector[Option[Int]] =
  // Follow the instruction transitions backwards so one breadth-first search from the shelters
  // covers every cell that can still reach one.
  val predecessors = moves
    .foldLeft(Vector.fill(cellCount)(Vector.empty[Int])) { case (edges, row) =>
      row.zipWithIndex.foldLeft(edges) { case (current, (target, source)) =>
        current.updated(target, current(target) :+ source)
      }
    }
  val seeded = shelters.toVector.sorted
    .foldLeft(Vector.fill(cellCount)(Option.empty[Int]))((distances, shelter) =>
      distances.updated(shelter, Some(0))
    )

  @tailrec
  def loop(pending: Queue[(Int, Int)], distances: Vector[Option[Int]]): Vector[Option[Int]] =
    pending.dequeueOption match
      case None                           => distances
      case Some(((cell, distance), rest)) =>
        val (nextPending, nextDistances) = predecessors(cell)
          .foldLeft((rest, distances)) { case ((queue, known), predecessor) =>
            if known(predecessor).isDefined then (queue, known)
            else
              (
                queue.enqueue((predecessor, distance + 1)),
                known.updated(predecessor, Some(distance + 1)),
              )
          }
        loop(nextPending, nextDistances)
  end loop

  loop(Queue.from(shelters.toVector.sorted.map(shelter => (shelter, 0))), seeded)
end shelterDistances

/** Reject robots whose gadgets share a cell, naming the first shared cell in reading order. */
private def rejectSharedCells(regionNumber: Int, gadgets: Vector[Gadget]): Either[AocError, Unit] =
  val shared = gadgets.zipWithIndex
    .flatMap((gadget, index) => gadget.cells.map(cell => (cell, index))).groupBy { case (cell, _) =>
      cell
    }.toVector.sortBy { case (cell, _) => (cell.row, cell.column) }.collectFirst {
      case (cell, holders) if holders.distinctBy((_, index) => index).length > 1 =>
        (cell, holders.map((_, index) => index).distinct.sorted)
    }
  shared match
    case None                  => Right(())
    case Some((cell, holders)) =>
      val robots = holders.map(_ + 1).mkString(" and ")
      val place = s"(${cell.row}, ${cell.column})"
      Left(
        AocError.ValidationError(s"region $regionNumber: robots $robots share walkable cell $place")
      )
end rejectSharedCells
