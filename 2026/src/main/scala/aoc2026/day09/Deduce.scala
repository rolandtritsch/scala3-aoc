package aoc2026.day09

import aoc2026.util.AocError

/** Possible trace shapes at every cell; `None` marks an obstruction that connects nowhere. */
type Possibilities = Vector[Vector[Option[Set[TraceShape]]]]

/** Deduce every damaged trace shape the connectivity constraints force. */
def deduce(board: Board): Either[AocError, Possibilities] = iterate(initialPossibilities(board))

/** Initial possibilities: obstructions blocked, intact traces fixed, damaged traces open. */
private def initialPossibilities(board: Board): Possibilities = board.rows.map(_.map {
  case Cell.Obstruction  => None
  case Cell.Damaged      => Some(allShapes)
  case Cell.Trace(shape) => Some(Set(shape))
})

/** Repeat deduction passes until no cell's possibilities shrink any further. */
private def iterate(current: Possibilities): Either[AocError, Possibilities] = refinePass(current)
  .fold(error => Left(error), next => if next == current then Right(next) else iterate(next))

/** One synchronous pass of neighbour-consistency filtering over the whole grid. */
private def refinePass(current: Possibilities): Either[AocError, Possibilities] = current
  .zipWithIndex
  .foldLeft[Either[AocError, Vector[Vector[Option[Set[TraceShape]]]]]](Right(Vector.empty)) {
    case (acc, (row, rowIndex)) => acc
        .flatMap(built => refineRow(row, rowIndex, current).map(built :+ _))
  }
end refinePass

/** Filter every cell in one row against the current possibilities of its neighbours. */
private def refineRow(
    row: Vector[Option[Set[TraceShape]]],
    rowIndex: Int,
    current: Possibilities,
): Either[AocError, Vector[Option[Set[TraceShape]]]] = row.zipWithIndex
  .foldLeft[Either[AocError, Vector[Option[Set[TraceShape]]]]](Right(Vector.empty)) {
    case (acc, (existing, colIndex)) => acc
        .flatMap(built => refineCell(existing, rowIndex, colIndex, current).map(built :+ _))
  }
end refineRow

/** Drop shapes of one cell that no neighbour could reciprocate. */
private def refineCell(
    existing: Option[Set[TraceShape]],
    row: Int,
    col: Int,
    current: Possibilities,
): Either[AocError, Option[Set[TraceShape]]] = existing match
  case None         => Right(None)
  case Some(shapes) =>
    val kept = shapes.filter(shape => compatible(shape, row, col, current))
    if kept.isEmpty then
      Left(AocError.ValidationError(s"no valid trace shape at row $row, column $col"))
    else Right(Some(kept))
end refineCell

/** Whether every connection of the shape agrees with the neighbouring cell's possibilities. */
private def compatible(shape: TraceShape, row: Int, col: Int, current: Possibilities): Boolean =
  Direction.values.forall(direction => matchesNeighbour(shape, direction, row, col, current))

/** Whether one side of the shape agrees with the cell across that edge. */
private def matchesNeighbour(
    shape: TraceShape,
    direction: Direction,
    row: Int,
    col: Int,
    current: Possibilities,
): Boolean =
  val (deltaRow, deltaCol) = offset(direction)
  val neighbourRow = row + deltaRow
  val neighbourCol = col + deltaCol
  val connectsOut = connects(shape, direction)
  val insideGrid = neighbourRow >= 0 && neighbourRow < current.length && neighbourCol >= 0 &&
    neighbourCol < current(neighbourRow).length
  if !insideGrid then !connectsOut
  else
    current(neighbourRow)(neighbourCol) match
      case None         => !connectsOut
      case Some(shapes) =>
        val back = opposite(direction)
        if connectsOut then shapes.exists(candidate => connects(candidate, back))
        else shapes.exists(candidate => !connects(candidate, back))
end matchesNeighbour

/** Print time of one trace shape at the given zero-based row and column. */
private def printTime(shape: TraceShape, row: Int, col: Int): Long = baseTime(shape) *
  (1L + row.toLong + 1000L * col.toLong)

/** Sum the print times of all traces that are intact or have a deduced shape. */
def totalTime(possibilities: Possibilities): Long =
  val times =
    for
      (row, rowIndex) <- possibilities.zipWithIndex
      (cell, colIndex) <- row.zipWithIndex
      shapes <- cell.toSeq if shapes.size == 1
      shape <- shapes.toSeq
    yield printTime(shape, rowIndex, colIndex)
  times.sum
end totalTime
