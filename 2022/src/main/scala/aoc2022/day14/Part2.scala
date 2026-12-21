package aoc2022.day14

/** Number of sand units at rest when the source becomes blocked by sand. */
def part2(scan: RockScan): Int = scan.rocks.map(_.y).maxOption match
  case None          => 0
  case Some(deepest) =>
    // An infinite floor sits two rows below the deepest rock in the scan.
    val floorRow = deepest + 2
    @scala.annotation.tailrec
    def settle(sand: Point, occupied: Set[Point]): Point =
      val candidates =
        Seq(Point(sand.x, sand.y + 1), Point(sand.x - 1, sand.y + 1), Point(sand.x + 1, sand.y + 1))
      candidates.find(candidate => candidate.y < floorRow && !occupied.contains(candidate)) match
        case Some(next) => settle(next, occupied)
        case None       => sand
    end settle
    @scala.annotation.tailrec
    def pour(occupied: Set[Point], resting: Int): Int = settle(source, occupied) match
      case point if point == source => resting + 1
      case point                    => pour(occupied + point, resting + 1)
    pour(scan.rocks, 0)
end part2
