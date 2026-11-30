package aoc2017.day06

import scala.annotation.tailrec

def part2(input: Input): Int =
  @tailrec
  def loop(banks: Vector[Int], seen: Map[Vector[Int], Int], cycles: Int): Int = seen
    .get(banks) match
    case Some(firstCycle) => cycles - firstCycle
    case None             =>
      val maxVal = banks.max
      val idx = banks.indexOf(maxVal)
      val redistributed = redistribute(banks.updated(idx, 0), maxVal, (idx + 1) % banks.length)
      loop(redistributed, seen + (banks -> cycles), cycles + 1)
  end loop

  @tailrec
  def redistribute(banks: Vector[Int], blocks: Int, idx: Int): Vector[Int] =
    if blocks == 0 then banks
    else redistribute(banks.updated(idx, banks(idx) + 1), blocks - 1, (idx + 1) % banks.length)

  loop(input.banks, Map.empty, 0)
end part2
