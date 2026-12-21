package aoc2021.day11

import scala.annotation.tailrec

/** Flatten a validated grid into row-major energy values. */
private[day11] def levelsOf(grid: IndexedSeq[IndexedSeq[Energy]]): Vector[Int] = grid
  .flatMap(_.map(energyValue)).toVector

/** The eight adjacent row-major positions of one grid index that stay inside the grid. */
private def neighbors(rows: Int, cols: Int, index: Int): Seq[Int] =
  val row = index / cols
  val column = index % cols
  for
    rowOffset <- -1 to 1
    columnOffset <- -1 to 1 if rowOffset != 0 || columnOffset != 0
    neighborRow = row + rowOffset
    neighborColumn = column + columnOffset
    if neighborRow >= 0 && neighborRow < rows && neighborColumn >= 0 && neighborColumn < cols
  yield neighborRow * cols + neighborColumn
end neighbors

/** Resolve every pending flash, incrementing neighbours and enqueueing newly ready octopuses.
  *
  * A pending index may be enqueued more than once before it is processed; the `flashed` set skips
  * the duplicates so each octopus flashes at most once per step.
  */
@tailrec
private def cascade(
    levels: Vector[Int],
    flashed: Set[Int],
    pending: List[Int],
    rows: Int,
    cols: Int,
): (Vector[Int], Set[Int]) = pending match
  case Nil           => (levels, flashed)
  case index :: rest =>
    if flashed.contains(index) then cascade(levels, flashed, rest, rows, cols)
    else
      val updatedFlashed = flashed + index
      val (increased, newlyReady) = neighbors(rows, cols, index)
        .foldLeft((levels, List.empty[Int])) { case ((currentLevels, ready), neighbor) =>
          val neighborLevel = currentLevels(neighbor) + 1
          val updatedLevels = currentLevels.updated(neighbor, neighborLevel)
          val nextReady =
            if neighborLevel > 9 && !updatedFlashed.contains(neighbor) then neighbor :: ready
            else ready
          (updatedLevels, nextReady)
        }
      cascade(increased, updatedFlashed, newlyReady ::: rest, rows, cols)
end cascade

/** Run one energy step over a flattened grid, returning the next levels and the flash count. */
private[day11] def simulateStep(levels: Vector[Int], rows: Int, cols: Int): (Vector[Int], Int) =
  val incremented = levels.map(_ + 1)
  val pending = incremented.indices.filter(index => incremented(index) > 9).toList
  val (cascaded, flashed) = cascade(incremented, Set.empty, pending, rows, cols)
  val reset = flashed.foldLeft(cascaded)((current, index) => current.updated(index, 0))
  (reset, flashed.size)
end simulateStep
