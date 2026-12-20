package aoc2020.day11

/** The eight surrounding directions, used both for adjacency and for line of sight. */
private val directionOffsets: Seq[(Int, Int)] =
  for
    rowOffset <- -1 to 1
    columnOffset <- -1 to 1 if rowOffset != 0 || columnOffset != 0
  yield (rowOffset, columnOffset)

/** The seat at a grid position, or `None` when the position is outside the grid. */
private def cellAt(
    rows: IndexedSeq[IndexedSeq[SeatState]],
    row: Int,
    column: Int,
): Option[SeatState] =
  if row < 0 || column < 0 then None else rows.lift(row).flatMap(_.lift(column))
end cellAt

/** Number of occupied seats anywhere in the grid. */
private def occupiedCount(rows: IndexedSeq[IndexedSeq[SeatState]]): Int = rows.iterator.flatten
  .count(seat => seat == SeatState.Occupied)

/** Apply the seating rule to one seat given its occupied-seat count and tolerance. */
private def nextState(seat: SeatState, occupiedCount: Int, tolerance: Int): SeatState = seat match
  case SeatState.Floor    => SeatState.Floor
  case SeatState.Empty    => if occupiedCount == 0 then SeatState.Occupied else SeatState.Empty
  case SeatState.Occupied =>
    if occupiedCount >= tolerance then SeatState.Empty else SeatState.Occupied
