package aoc2025.day07

/** Count every splitter reached by a tachyon beam travelling downward from S.
  *
  * Beams converging on the same cell travel together, so each row's active beams are a set of
  * columns. A beam hitting a splitter stops and emits new beams immediately left and right.
  */
def part1(manifold: Manifold): Long =
  val (_, splits) = manifold.rows.drop(1)
    .foldLeft((Set(manifold.startColumn), 0L)) { case ((beams, count), row) =>
      beams.foldLeft((Set.empty[Int], count)) { case ((next, total), column) =>
        row(column) match
          case Cell.Splitter => (next + (column - 1) + (column + 1), total + 1)
          case _             => (next + column, total)
      }
    }
  splits
end part1
