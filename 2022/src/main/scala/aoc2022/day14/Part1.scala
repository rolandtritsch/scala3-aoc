package aoc2022.day14

/** The sand pour point at the top of the cave. */
val source: Point = Point(500, 0)

/** Number of sand units that come to rest before sand escapes into the abyss. */
def part1(scan: RockScan): Int = abyssRow(scan) match
  case None         => 0
  case Some(maxRow) =>
    @scala.annotation.tailrec
    def settle(sand: Point, occupied: Set[Point]): Option[Point] =
      val candidates =
        Seq(Point(sand.x, sand.y + 1), Point(sand.x - 1, sand.y + 1), Point(sand.x + 1, sand.y + 1))
      candidates.find(candidate => !occupied.contains(candidate)) match
        case Some(next) if next.y > maxRow => None
        case Some(next)                    => settle(next, occupied)
        case None                          => Some(sand)
    end settle
    @scala.annotation.tailrec
    def pour(occupied: Set[Point], resting: Int): Int = settle(source, occupied) match
      case None        => resting
      case Some(point) => pour(occupied + point, resting + 1)
    pour(scan.rocks, 0)
end part1
