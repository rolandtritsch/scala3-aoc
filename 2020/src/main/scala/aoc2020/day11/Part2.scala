package aoc2020.day11

import scala.annotation.tailrec

/** Visible occupied seats that cause an occupied seat to become empty in part 2. */
private val visibleTolerance = 5

/** Count occupied seats once the line-of-sight seating simulation reaches equilibrium. */
def part2(input: Input): Int =
  @tailrec
  def simulate(rows: IndexedSeq[IndexedSeq[SeatState]]): IndexedSeq[IndexedSeq[SeatState]] =
    val next = rows.iterator.zipWithIndex.map { case (row, rowIndex) =>
      row.iterator.zipWithIndex.map { case (seat, columnIndex) =>
        nextState(seat, occupiedVisible(rows, rowIndex, columnIndex), visibleTolerance)
      }.toIndexedSeq
    }.toIndexedSeq
    if next == rows then rows else simulate(next)
  end simulate
  occupiedCount(simulate(input.rows))
end part2

/** Count occupied first seats visible along each of the eight directions. */
private def occupiedVisible(rows: IndexedSeq[IndexedSeq[SeatState]], row: Int, column: Int): Int =
  directionOffsets.count { case (rowOffset, columnOffset) =>
    firstVisibleSeat(rows, row + rowOffset, column + columnOffset, rowOffset, columnOffset)
      .contains(SeatState.Occupied)
  }

/** The first non-floor seat along a direction from a position, or `None` at the grid edge. */
@tailrec
private def firstVisibleSeat(
    rows: IndexedSeq[IndexedSeq[SeatState]],
    row: Int,
    column: Int,
    rowOffset: Int,
    columnOffset: Int,
): Option[SeatState] = cellAt(rows, row, column) match
  case None                  => None
  case Some(SeatState.Floor) =>
    firstVisibleSeat(rows, row + rowOffset, column + columnOffset, rowOffset, columnOffset)
  case x @ Some(_) => x
end firstVisibleSeat
