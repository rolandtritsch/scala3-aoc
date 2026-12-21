package aoc2021.day19

import aoc2021.util.AocError

/** The largest Manhattan distance between any two aligned scanner positions. */
def part2(input: Input): Either[AocError, Int] = reconstruct(input.scanners)
  .map(placed => largestManhattanDistance(placed.map(_.position)))

/** The largest Manhattan distance over every pair of positions; 0 when fewer than two exist. */
private def largestManhattanDistance(positions: Seq[Point3]): Int =
  val distances =
    for
      (position, index) <- positions.zipWithIndex
      other <- positions.drop(index + 1)
    yield manhattanDistance(position, other)
  distances.foldLeft(0)(math.max)
end largestManhattanDistance

private def manhattanDistance(first: Point3, second: Point3): Int = math.abs(first.x - second.x) +
  math.abs(first.y - second.y) + math.abs(first.z - second.z)
