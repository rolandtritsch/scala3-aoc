package aoc2018.day06

/** Find the size of the largest area that is not infinite.
  *
  * Each integer grid point inside the coordinates' bounding box is counted for the coordinate whose
  * Manhattan distance to it is strictly smallest; a point tied between two or more coordinates is
  * counted for none. A coordinate whose closest area reaches the bounding-box perimeter extends
  * unboundedly outward, so its area is infinite and excluded; the answer is the largest remaining
  * finite area.
  */
def part1(points: Seq[Point]): Int =
  val minX = points.map(_.x).min
  val maxX = points.map(_.x).max
  val minY = points.map(_.y).min
  val maxY = points.map(_.y).max
  val areas = Array.fill(points.size)(0)
  val infinite = Array.fill(points.size)(false)
  for
    x <- minX to maxX
    y <- minY to maxY
  do
    for index <- closestIndex(x, y, points) do
      areas(index) += 1
      infinite(index) = infinite(index) || (x == minX || x == maxX || y == minY || y == maxY)
  // The puzzle guarantees at least one finite area; 0 is an unreachable fallback.
  points.indices.filterNot(infinite).map(areas).maxOption.getOrElse(0)
end part1

private def closestIndex(x: Int, y: Int, points: Seq[Point]): Option[Int] = points.indices
  .foldLeft((Option.empty[Int], Int.MaxValue)) { case ((best, bestDistance), index) =>
    val distance = manhattan(x, y, points(index))
    if distance < bestDistance then (Some(index), distance)
    else if distance == bestDistance then (None, bestDistance)
    else (best, bestDistance)
  }._1
end closestIndex

private def manhattan(x: Int, y: Int, point: Point): Int = math.abs(x - point.x) +
  math.abs(y - point.y)
