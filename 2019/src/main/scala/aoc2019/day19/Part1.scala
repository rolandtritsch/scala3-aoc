package aoc2019.day19

/** Day 19: Tractor Beam — use the drone program to scan points.
  *
  * Part 1: count how many points in the 50x50 area (X=0..49, Y=0..49) are affected by the tractor
  * beam.
  */
def part1(input: Input): Long =
  val size = 50
  (0L until size).flatMap: y =>
    (0L until size).map: x =>
      val result = execute(input.program, Seq(x, y))
      result.outputs.headOption.getOrElse(0L)
  .sum
end part1
