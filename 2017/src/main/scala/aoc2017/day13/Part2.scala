package aoc2017.day13

import scala.annotation.tailrec

def part2(input: Input): Long =
  val layers = input.layers.values.toVector.sortBy(_.depth)
  val constraints = layers.map { layer =>
    val period = 2 * (layer.range - 1)
    (layer.depth, if period == 0 then 1 else period)
  }

  @tailrec
  def findDelay(delay: Long): Long =
    if constraints.forall((depth, period) => (delay + depth) % period != 0) then delay
    else findDelay(delay + 1)

  findDelay(0)
end part2
