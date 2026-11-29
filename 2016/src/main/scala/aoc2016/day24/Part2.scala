package aoc2016.day24

/** The fewest steps to start at landmark 0, visit every other landmark at least once, and return.
  *
  * This reuses the same landmark distance graph and Held-Karp search as part 1, but requires the
  * route to finish back at landmark 0. Returns `None` if some landmark is unreachable.
  */
def part2(input: Input): Option[Int] = distanceMatrix(input)
  .map(distances => shortestTour(distances, 0, 1, returnToStart = true, Map.empty)._1)
