package aoc2020.day11

import scala.annotation.tailrec

/** Adjacent occupied seats that cause an occupied seat to become empty in part 1. */
private val adjacentTolerance = 4

/** Count occupied seats once the adjacent-seat seating simulation reaches equilibrium. */
def part1(input: Input): Int =
  @tailrec
  def simulate(rows: IndexedSeq[IndexedSeq[SeatState]]): IndexedSeq[IndexedSeq[SeatState]] =
    val next = rows.iterator.zipWithIndex.map { case (row, rowIndex) =>
      row.iterator.zipWithIndex.map { case (seat, columnIndex) =>
        nextState(seat, occupiedAdjacent(rows, rowIndex, columnIndex), adjacentTolerance)
      }.toIndexedSeq
    }.toIndexedSeq
    if next == rows then rows else simulate(next)
  end simulate
  occupiedCount(simulate(input.rows))
end part1

private def occupiedAdjacent(rows: IndexedSeq[IndexedSeq[SeatState]], row: Int, column: Int): Int =
  directionOffsets.count { case (rowOffset, columnOffset) =>
    cellAt(rows, row + rowOffset, column + columnOffset).contains(SeatState.Occupied)
  }
