package aoc2021.day05

/** Count the grid points covered by at least two of the supplied point sets.
  *
  * Each segment contributes its covered points as one entry, so the same segment never counts twice
  * toward the two-line threshold.
  */
def countOverlappingPoints(coveredPoints: Seq[Seq[Point]]): Int =
  val counts = coveredPoints.foldLeft(Map.empty[Point, Int]) { (accumulated, points) =>
    points
      .foldLeft(accumulated)((inner, point) => inner.updated(point, inner.getOrElse(point, 0) + 1))
  }
  counts.values.count(_ >= 2)
end countOverlappingPoints
