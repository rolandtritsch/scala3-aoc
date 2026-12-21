package aoc2022.day12

/** Fewest steps from the start square to the goal square. */
def part1(heightmap: Heightmap): Option[Int] =
  shortestPath(heightmap, heightmap.start, heightmap.end)
