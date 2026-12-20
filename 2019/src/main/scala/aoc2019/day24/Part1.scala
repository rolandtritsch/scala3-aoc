package aoc2019.day24

import scala.annotation.tailrec

/** Find the first layout that appears twice and return its biodiversity rating. */
def part1(initial: Grid): Long =
  @tailrec
  def findRepeated(seen: Set[Vector[Cell]], grid: Grid): Long =
    val next = grid.next
    if seen.contains(next.cells) then next.biodiversityRating
    else findRepeated(seen + grid.cells, next)

  findRepeated(Set.empty, initial)
end part1
