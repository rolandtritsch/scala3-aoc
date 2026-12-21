package aoc2020.day24

/** Count of black tiles after 100 simultaneous daily flips of the hexagonal tile floor. */
def part2(input: Input): Int = (1 to 100)
  .foldLeft(initialBlackTiles(input.paths))((black, _) => nextDay(black)).size

/** Apply one day of the exhibit's flipping rules simultaneously to every tile. */
private def nextDay(black: Set[Coordinate]): Set[Coordinate] =
  val candidates = black ++ black.flatMap(neighbours)
  candidates.filter { tile =>
    val blackNeighbours = neighbours(tile).count(black.contains)
    if black.contains(tile) then blackNeighbours == 1 || blackNeighbours == 2
    else blackNeighbours == 2
  }
end nextDay
