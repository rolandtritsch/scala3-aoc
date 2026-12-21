package aoc2020.day24

/** Set of black tiles after every path toggles its destination tile once per occurrence. */
private[day24] def initialBlackTiles(paths: Seq[Seq[Direction]]): Set[Coordinate] = paths
  .foldLeft(Set.empty[Coordinate]) { (black, path) =>
    val tile = path.foldLeft(Coordinate(0, 0))(move)
    if black.contains(tile) then black - tile else black + tile
  }
