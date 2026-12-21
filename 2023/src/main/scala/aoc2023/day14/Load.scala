package aoc2023.day14

/** Total load on the north support beams.
  *
  * A rounded rock in the row at `index` from the north edge weighs the number of rows from that row
  * to the south edge, inclusive.
  */
def load(platform: Platform): Int = platform.rows.zipWithIndex
  .foldLeft(0) { case (total, (row, index)) =>
    total + row.count(_ == Cell.Rounded) * (height(platform) - index)
  }
