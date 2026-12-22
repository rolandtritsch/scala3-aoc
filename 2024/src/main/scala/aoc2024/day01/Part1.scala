package aoc2024.day01

/** Total distance between left and right location IDs paired in ascending order. */
def part1(lists: LocationLists): Long = lists.left.sorted.zip(lists.right.sorted)
  .map((left, right) => math.abs(left - right)).sum
