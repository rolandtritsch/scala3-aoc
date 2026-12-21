package aoc2021.day19

/** One aligned scanner's canonical beacons, position, and distance multiset. */
private final case class PlacedScanner(
    beacons: Seq[Point3],
    position: Point3,
    distances: Map[Long, Int],
)
end PlacedScanner
