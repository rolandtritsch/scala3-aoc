package aoc2024.day15

/** The GPS coordinate of a box whose closest edge is at `position`: 100 times its row plus its
  * column.
  */
def gps(position: Position): Int = 100 * position.row + position.col
