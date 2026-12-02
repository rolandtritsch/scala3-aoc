package aoc2018.day06

/** Size of the region containing every location whose total Manhattan distance to all coordinates
  * is below the given limit.
  *
  * A location outside the coordinates' bounding box can still belong to the region, but moving one
  * step farther outside adds at least one per coordinate to the total distance, so the region
  * cannot extend more than `(limit - 1) / points.size` steps beyond the box on any side.
  */
def part2(points: Seq[Point]): Int = regionSize(points, 10000)

private[day06] def regionSize(points: Seq[Point], limit: Int): Int =
  val minX = points.map(_.x).min
  val maxX = points.map(_.x).max
  val minY = points.map(_.y).min
  val maxY = points.map(_.y).max
  val margin = (limit - 1) / points.size
  (for
    x <- (minX - margin) to (maxX + margin)
    y <- (minY - margin) to (maxY + margin)
  yield totalDistance(x, y, points) < limit).count(identity)
end regionSize

private def totalDistance(x: Int, y: Int, points: Seq[Point]): Int = points
  .foldLeft(0)((sum, point) => sum + manhattan(x, y, point))
