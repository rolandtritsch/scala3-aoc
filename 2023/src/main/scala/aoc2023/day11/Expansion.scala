package aoc2023.day11

/** Sum of shortest-path lengths between every unordered pair of galaxies once each empty row and
  * column is stretched to `factor` times its original size.
  *
  * Shortest paths move one cell at a time up, down, left, or right, so their length is the
  * Manhattan distance between the two expanded positions.
  */
def shortestPathSum(universe: Universe, factor: Long): Long =
  val positions = expandedPositions(universe, factor)
  positions.zipWithIndex.foldLeft(0L) { case (total, (position, index)) =>
    total + positions.drop(index + 1).map(other => distance(position, other)).sum
  }

/** Every galaxy's coordinate once empty rows and columns are stretched to `factor` times their
  * original size: a galaxy shifts by `factor - 1` for each empty line before it.
  */
def expandedPositions(universe: Universe, factor: Long): Seq[ExpandedPosition] =
  val occupiedRows = universe.galaxies.map(_.row).toSet
  val occupiedColumns = universe.galaxies.map(_.column).toSet
  val emptyRows = (0 until universe.rowCount).filterNot(occupiedRows.contains)
  val emptyColumns = (0 until universe.columnCount).filterNot(occupiedColumns.contains)
  universe.galaxies.map { galaxy =>
    ExpandedPosition(
      expand(galaxy.row, emptyRows, factor),
      expand(galaxy.column, emptyColumns, factor),
    )
  }
end expandedPositions

/** Map one coordinate into expanded units, counting only the empty lines before it. */
private def expand(coordinate: Int, emptyLines: Seq[Int], factor: Long): Long =
  val stretched = emptyLines.count(_ < coordinate) * (factor - 1L)
  coordinate.toLong + stretched

/** Manhattan distance between two expanded positions. */
private def distance(first: ExpandedPosition, second: ExpandedPosition): Long =
  val rows = math.abs(first.row - second.row)
  val columns = math.abs(first.column - second.column)
  rows + columns
