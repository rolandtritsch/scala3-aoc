package aoc2019.day19

import scala.annotation.tailrec

/** Day 19: Tractor Beam — Part 2.
  *
  * Find the 100x100 square closest to the emitter that fits entirely within the tractor beam. The
  * beam gets wider as it travels away from the emitter.
  *
  * For each row y we locate the left edge of the beam. Starting from y = 0 we search upward until
  * we find a row y where the beam covers both (x, y) and (x + 99, y), where x is the left edge of
  * the beam at row y + 99 (the bottom row of the candidate square). The first such y gives the
  * square closest to the emitter; the answer is x * 10000 + y.
  */
def part2(input: Input): Long =
  val size = 100

  /** Probe the drone at (x, y) — returns true when the tractor beam is pulling. */
  def inBeam(x: Long, y: Long): Boolean =
    val result = execute(input.program, Seq(x, y))
    result.outputs.headOption.getOrElse(0L) == 1L

  /** Find the first x >= startX where the tractor beam is present at row y. */
  @tailrec
  def findLeft(y: Long, startX: Long): Long =
    if inBeam(startX, y) then startX else findLeft(y, startX + 1)

  /** Scan rows upward until we find a 100x100 square entirely within the beam.
    *
    * `prevLeft` is the left edge of the beam at the previously-scanned row (y - 1 + size), used as
    * a lower bound for the left edge at the current bottom row, since the left edge moves
    * monotonically rightward as y increases.
    */
  @tailrec
  def solve(y: Long, prevLeft: Long): Long =
    val bottomRow = y + size - 1
    val x = findLeft(bottomRow, prevLeft) // left edge of beam at the square's bottom row

    // The square at (x, y) fits if its top row (y) covers both the left edge (x) and the right
    // edge (x + size - 1). Since the beam widens as y increases, if the top row is wide enough
    // then every row below it is at least as wide.
    if inBeam(x, y) && inBeam(x + size - 1, y) then x * 10000 + y else solve(y + 1, x)
  end solve

  solve(0L, 0L)
end part2
