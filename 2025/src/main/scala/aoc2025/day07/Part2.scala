package aoc2025.day07

/** Count the timelines a quantum tachyon particle ends up on after every splitter sends it both
  * left and right.
  *
  * A column's count is how many timelines arrive there. A splitter hands its whole count to both
  * neighbouring columns, and a Map keeps counts of beams converging on the same column together
  * instead of enumerating every path.
  */
def part2(manifold: Manifold): Long = manifold.rows.drop(1)
  .foldLeft(Map(manifold.startColumn -> 1L)) { (beams, row) =>
    beams.foldLeft(Map.empty[Int, Long]) { case (next, (column, count)) =>
      row(column) match
        case Cell.Splitter => addBeam(addBeam(next, column - 1, count), column + 1, count)
        case _             => addBeam(next, column, count)
    }
  }.values.sum
end part2

/** Add the timelines arriving at one column to the next row's active beams. */
private def addBeam(beams: Map[Int, Long], column: Int, count: Long): Map[Int, Long] = beams
  .updated(column, beams.getOrElse(column, 0L) + count)
