package aoc2021.day05

/** Points covered by any supported segment, inclusive of both endpoints.
  *
  * Steps one grid unit in each changing coordinate; validated input guarantees the segment is
  * horizontal, vertical, or at 45 degrees, so `length` steps reach `to` exactly.
  */
private def segmentPoints(segment: Segment): Seq[Point] =
  val from = segment.from
  val to = segment.to
  val dx = Integer.signum(to.x - from.x)
  val dy = Integer.signum(to.y - from.y)
  val length = math.max(math.abs(to.x - from.x), math.abs(to.y - from.y))
  (0 to length).map(step => Point(from.x + dx * step, from.y + dy * step))
end segmentPoints

/** Count the points covered by at least two vent segments of any orientation. */
def part2(input: Input): Int = countOverlappingPoints(input.segments.map(segmentPoints))
