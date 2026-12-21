package aoc2022.day08

import scala.annotation.tailrec

/** Trees a tree at `position` can see in `direction`.
  *
  * Counts the first tree at least as tall as the tree itself, since that one blocks the view, and
  * stops there; heightsToward is lazy so the rest of the row or column is never walked.
  */
def viewingDistance(forest: Forest, position: Position, height: Height, direction: Direction): Int =
  @tailrec
  def loop(remaining: LazyList[Height], seen: Int): Int = remaining match
    case LazyList()    => seen
    case head #:: tail => if shorterThan(head, height) then loop(tail, seen + 1) else seen + 1
  loop(heightsToward(forest, position, direction), 0)
end viewingDistance

/** Product of the four viewing distances around a tree. */
def scenicScore(forest: Forest, position: Position, height: Height): Int = Direction.values
  .map(direction => viewingDistance(forest, position, height, direction)).product

/** Highest scenic score over every tree in the forest. */
def part2(forest: Forest): Int = forest.heights.toSeq.map { case (position, height) =>
  scenicScore(forest, position, height)
}.maxOption.fold(0)(identity)
