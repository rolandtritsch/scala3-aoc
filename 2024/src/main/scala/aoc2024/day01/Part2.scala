package aoc2024.day01

/** Similarity score: each left location ID times its occurrences in the right list. */
def part2(lists: LocationLists): Long =
  val rightCounts = lists.right.groupMapReduce(identity)(_ => 1L)(_ + _)
  lists.left.map(id => id * rightCounts.getOrElse(id, 0L)).sum
