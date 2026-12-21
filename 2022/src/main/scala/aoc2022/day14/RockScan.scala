package aoc2022.day14

/** All solid rock points traced by the scan. */
final case class RockScan(rocks: Set[Point])

/** Deepest rock row; sand that falls below it escapes into the abyss. */
def abyssRow(scan: RockScan): Option[Int] = scan.rocks.map(_.y).maxOption
