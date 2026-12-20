package aoc2020.day24

/** Count of tiles left black after flipping every path's destination tile once per occurrence. */
def part1(input: Input): Int = input.paths.foldLeft(Set.empty[Coordinate]) { (black, path) =>
  val tile = path.foldLeft(Coordinate(0, 0))(move)
  if black.contains(tile) then black - tile else black + tile
}.size
