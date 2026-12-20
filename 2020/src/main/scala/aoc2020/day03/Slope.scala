package aoc2020.day03

import scala.annotation.tailrec

/** A toboggan slope: columns moved `right` per `down` rows descended.
  *
  * Slopes are always code-defined constants, so `down` is positive.
  */
final case class Slope(right: Int, down: Int)

/** Count the trees encountered descending `slope` from the top-left square onward.
  *
  * The map repeats indefinitely to the right, so the column wraps around each row's width.
  */
def treesOnSlope(input: Input, slope: Slope): Int =
  val width = input.rows.headOption.fold(0)(_.length)
  if width == 0 then 0
  else
    @tailrec
    def descend(rowIndex: Int, columnIndex: Int, count: Int): Int = input.rows.lift(rowIndex) match
      case None      => count
      case Some(row) =>
        val encountered = row.lift(columnIndex).contains(Terrain.Tree)
        descend(
          rowIndex + slope.down,
          (columnIndex + slope.right) % width,
          if encountered then count + 1 else count,
        )
    end descend
    descend(slope.down, slope.right % width, 0)
end treesOnSlope
