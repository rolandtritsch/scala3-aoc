package aoc2016.day24

/** The fewest steps to start at landmark 0 and visit every other landmark at least once.
  *
  * The robot only needs the shortest distance between each pair of landmarks, so the map reduces to
  * a complete weighted graph. Held-Karp dynamic programming over the visited subset then finds the
  * shortest route that starts at 0 and covers every landmark. Returns `None` if some landmark is
  * unreachable.
  */
def part1(input: Input): Option[Int] = distanceMatrix(input)
  .map(distances => shortestTour(distances, 0, 1, returnToStart = false, Map.empty)._1)
