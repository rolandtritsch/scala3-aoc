package aoc2021.day05

/** Points covered by a horizontal or vertical segment, inclusive of both endpoints.
  *
  * Returns an empty sequence for a diagonal segment, which part 1 ignores.
  */
private def axisAlignedPoints(segment: Segment): Seq[Point] =
  val from = segment.from
  val to = segment.to
  if from.y == to.y then
    (math.min(from.x, to.x) to math.max(from.x, to.x)).map(x => Point(x, from.y))
  else if from.x == to.x then
    (math.min(from.y, to.y) to math.max(from.y, to.y)).map(y => Point(from.x, y))
  else Seq.empty
end axisAlignedPoints

/** Count the points covered by at least two horizontal or vertical vent segments. */
def part1(input: Input): Int =
  val counts = input.segments.foldLeft(Map.empty[Point, Int]) { (accumulated, segment) =>
    axisAlignedPoints(segment)
      .foldLeft(accumulated)((inner, point) => inner.updated(point, inner.getOrElse(point, 0) + 1))
  }
  counts.values.count(_ >= 2)
end part1
