package aoc2022.day12

/** Fewest steps from any lowest-elevation square to the goal square. */
def part2(heightmap: Heightmap): Option[Int] =
  val starts = heightmap.heights.collect { case (position, Height(0)) => position }.toSeq
  shortestPathFrom(heightmap, starts, heightmap.end)
