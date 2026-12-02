package aoc2018.day01

import scala.annotation.tailrec

/** @return the first frequency reached twice while applying the change list repeatedly. */
def part2(input: Input): Int =
  val changes = input.changes.map(changeValue)

  @tailrec
  def loop(frequency: Int, seen: Set[Int], remaining: Seq[Int]): Int =
    remaining match
      case change +: rest =>
        val next = frequency + change
        if seen.contains(next) then next else loop(next, seen + next, rest)
      case Seq() => loop(frequency, seen, changes)
    end match
  end loop

  loop(0, Set(0), changes)
end part2
