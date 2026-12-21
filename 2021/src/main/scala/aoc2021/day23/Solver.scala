package aoc2021.day23

import scala.annotation.tailrec
import scala.collection.mutable
import scala.collection.mutable.PriorityQueue

import aoc2021.util.AocError

/** Find the least total energy required to organize every amphipod into its home room.
  *
  * Dijkstra's algorithm over packed board arrangements. Moving an amphipod within the hallway
  * without entering a room is never a legal move, because a stopped hallway amphipod is locked
  * there until it can move into its own room.
  */
private[day23] def minimumEnergy(input: Input): Either[AocError, Long] =
  val depth = input.rooms.headOption.fold(0)(_.occupants.length)
  if input.rooms.length != roomCount || depth <= 0 then
    Left(AocError.ValidationError("expected four non-empty side rooms"))
  else
    val start = initialState(input, depth)
    if isGoal(start, depth) then Right(0L)
    else
      val best = mutable.HashMap.empty[PackedState, Long]
      best.update(start, 0L)
      val queue = PriorityQueue.empty[(Long, PackedState)](using candidateOrdering)
      queue.enqueue((0L, start))

      @tailrec
      def loop(): Option[Long] =
        if queue.isEmpty then None
        else
          val (negDistance, state) = queue.dequeue()
          val distance = -negDistance
          if !best.get(state).contains(distance) then loop()
          else if isGoal(state, depth) then Some(distance)
          else
            neighbors(state, depth).foreach { case (nextState, moveCost) =>
              val nextDistance = distance + moveCost
              if nextDistance < best.getOrElse(nextState, Long.MaxValue) then
                best.update(nextState, nextDistance)
                queue.enqueue((-nextDistance, nextState))
            }
            loop()
      end loop

      loop().toRight(AocError.ValidationError("no arrangement of amphipods reaches the goal"))
end minimumEnergy

/** Distances are stored negated so the priority queue behaves as a min-heap. */
private val candidateOrdering: Ordering[(Long, PackedState)] = Ordering
  .by[(Long, PackedState), Long](_._1)

private def roomCellIndex(room: Int, slot: Int, depth: Int): Int = hallwayLength + room * depth +
  slot

private def initialState(input: Input, depth: Int): PackedState =
  val hallway = IndexedSeq.fill(hallwayLength)(0)
  val roomCells = input.rooms.flatMap(room => room.occupants.map(_.fold(0)(_.code)))
  packState(hallway ++ roomCells)

private def isGoal(state: PackedState, depth: Int): Boolean =
  val hallwayEmpty = (0 until hallwayLength).forall(column => cellAt(state, column) == 0)
  val roomsSorted = (0 until roomCount).forall { room =>
    (0 until depth).forall(slot => cellAt(state, roomCellIndex(room, slot, depth)) == room + 1)
  }
  hallwayEmpty && roomsSorted
end isGoal

private def neighbors(state: PackedState, depth: Int): Seq[(PackedState, Long)] =
  val cells = Array.tabulate(hallwayLength + roomCount * depth)(index => cellAt(state, index))
  val hallwayMoves = (0 until hallwayLength).flatMap { column =>
    speciesFromCode(cells(column)).toSeq
      .flatMap(species => movesFromHallway(state, cells, depth, column, species))
  }
  val roomMoves = (0 until roomCount).flatMap { room =>
    topOccupant(cells, room, depth).toSeq.flatMap { case (slot, species) =>
      movesFromRoom(state, cells, depth, room, slot, species)
    }
  }
  hallwayMoves ++ roomMoves
end neighbors

private def topOccupant(cells: Array[Int], room: Int, depth: Int): Option[(Int, Species)] =
  (0 until depth).iterator.map(slot => (slot, cells(roomCellIndex(room, slot, depth)))).find {
    case (_, code) => code != 0
  }.flatMap { case (slot, code) => speciesFromCode(code).map(species => (slot, species)) }

private def hallwayPathClear(cells: Array[Int], from: Int, to: Int): Boolean =
  if from < to then (from + 1 to to).forall(column => cells(column) == 0)
  else if from > to then (to until from).forall(column => cells(column) == 0)
  else true

/** The slot an entering amphipod settles into, or None when the room cannot accept it. */
private def destinationSlot(cells: Array[Int], room: Int, depth: Int): Option[Int] =
  val expected = room + 1
  val slots = (0 until depth).map(slot => cells(roomCellIndex(room, slot, depth)))
  val onlyOwnSpecies = slots.forall(value => value == 0 || value == expected)
  if !onlyOwnSpecies then None
  else
    slots.indexWhere(_ != 0) match
      case -1            => Some(depth - 1)
      case 0             => None
      case firstOccupied => Some(firstOccupied - 1)
end destinationSlot

private def movesFromHallway(
    state: PackedState,
    cells: Array[Int],
    depth: Int,
    column: Int,
    species: Species,
): Seq[(PackedState, Long)] =
  val entrance = species.roomColumn
  if !hallwayPathClear(cells, column, entrance) then Seq.empty
  else
    destinationSlot(cells, species.room, depth).toSeq.map { slot =>
      val target = roomCellIndex(species.room, slot, depth)
      val steps = math.abs(column - entrance) + slot + 1
      val moved = updated(updated(state, column, 0), target, species.code)
      (moved, steps.toLong * species.moveCost)
    }
end movesFromHallway

private def movesFromRoom(
    state: PackedState,
    cells: Array[Int],
    depth: Int,
    room: Int,
    slot: Int,
    species: Species,
): Seq[(PackedState, Long)] =
  val fromIndex = roomCellIndex(room, slot, depth)
  val exitColumn = 2 + 2 * room
  val stepsToHallway = slot + 1
  val hallwayMoves = (0 until hallwayLength).filterNot(roomEntranceColumns.contains)
    .withFilter(column => hallwayPathClear(cells, exitColumn, column)).map { column =>
      val moved = updated(updated(state, fromIndex, 0), column, species.code)
      val steps = stepsToHallway + math.abs(exitColumn - column)
      (moved, steps.toLong * species.moveCost)
    }
  val destinationMoves =
    if species.room == room then Seq.empty
    else
      val destinationEntrance = species.roomColumn
      if !hallwayPathClear(cells, exitColumn, destinationEntrance) then Seq.empty
      else
        destinationSlot(cells, species.room, depth).toSeq.map { destinationSlotIndex =>
          val target = roomCellIndex(species.room, destinationSlotIndex, depth)
          val steps = stepsToHallway + math.abs(exitColumn - destinationEntrance) +
            destinationSlotIndex + 1
          val moved = updated(updated(state, fromIndex, 0), target, species.code)
          (moved, steps.toLong * species.moveCost)
        }
  hallwayMoves ++ destinationMoves
end movesFromRoom
