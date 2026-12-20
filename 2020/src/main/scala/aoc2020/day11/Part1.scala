package aoc2020.day11

import scala.annotation.tailrec

private val neighborOffsets: Seq[(Int, Int)] =
  for
    rowOffset <- -1 to 1
    columnOffset <- -1 to 1 if rowOffset != 0 || columnOffset != 0
  yield (rowOffset, columnOffset)

/** Count occupied seats once the adjacent-seat seating simulation reaches equilibrium. */
def part1(input: Input): Int =
  @tailrec
  def simulate(rows: IndexedSeq[IndexedSeq[SeatState]]): IndexedSeq[IndexedSeq[SeatState]] =
    val next = rows.iterator.zipWithIndex.map { case (row, rowIndex) =>
      row.iterator.zipWithIndex.map { case (seat, columnIndex) =>
        nextState(seat, occupiedAdjacent(rows, rowIndex, columnIndex))
      }.toIndexedSeq
    }.toIndexedSeq
    if next == rows then rows else simulate(next)
  end simulate
  occupiedCount(simulate(input.rows))
end part1

private def occupiedAdjacent(rows: IndexedSeq[IndexedSeq[SeatState]], row: Int, column: Int): Int =
  neighborOffsets.count { case (rowOffset, columnOffset) =>
    cellAt(rows, row + rowOffset, column + columnOffset).contains(SeatState.Occupied)
  }

private def cellAt(
    rows: IndexedSeq[IndexedSeq[SeatState]],
    row: Int,
    column: Int,
): Option[SeatState] =
  if row < 0 || column < 0 then None else rows.lift(row).flatMap(_.lift(column))
end cellAt

private def nextState(seat: SeatState, occupiedCount: Int): SeatState = seat match
  case SeatState.Floor    => SeatState.Floor
  case SeatState.Empty    => if occupiedCount == 0 then SeatState.Occupied else SeatState.Empty
  case SeatState.Occupied => if occupiedCount >= 4 then SeatState.Empty else SeatState.Occupied

private def occupiedCount(rows: IndexedSeq[IndexedSeq[SeatState]]): Int = rows.iterator.flatten
  .count(seat => seat == SeatState.Occupied)
