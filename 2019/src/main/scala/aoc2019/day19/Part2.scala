package aoc2019.day19

import scala.annotation.tailrec

/** Day 19: Tractor Beam — Part 2.
  *
  * Find the 100x100 square closest to the emitter that fits entirely within the tractor beam. The
  * beam has a conical shape: for each row Y, the beam occupies a continuous range of X values,
  * starting at some left edge and extending to the right. As Y increases, the left edge moves right
  * slowly and the right edge moves right faster, widening the beam.
  *
  * Strategy: scan Y from 0 upward, find the left edge of the beam at each row, and check whether a
  * 100-wide square fits starting at that left edge.
  */

private def inBeam(program: Memory, x: Long, y: Long): Boolean = execute(program, Seq(x, y)).outputs
  .headOption.contains(1L)

@tailrec
private def findLeftEdge(program: Memory, y: Long, startX: Long): Long =
  if inBeam(program, startX, y) then startX else findLeftEdge(program, y, startX + 1)

def part2(input: Input): Long =
  val program = input.program

  @tailrec
  def loop(y: Long, prevLeftX: Long): Long =
    val leftX = findLeftEdge(program, y, prevLeftX)
    // Check if a 100x100 square fits starting at (leftX, y):
    // beam must reach leftX+99 at row y (top-right corner)
    // beam must be present at leftX and leftX+99 on row y+99 (bottom edge)
    if inBeam(program, leftX + 99, y) && inBeam(program, leftX, y + 99) &&
      inBeam(program, leftX + 99, y + 99)
    then leftX * 10000L + y
    else loop(y + 1, leftX)
  end loop

  loop(0L, 0L)
end part2
