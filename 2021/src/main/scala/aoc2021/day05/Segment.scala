package aoc2021.day05

/** A vent line segment spanning both of its endpoints. */
final case class Segment(from: Point, to: Point)
end Segment

/** Whether a segment is horizontal, vertical, or at exactly 45 degrees.
  *
  * The puzzle guarantees every vent line has one of these three slopes.
  */
def hasSupportedSlope(segment: Segment): Boolean =
  val dx = math.abs(segment.to.x - segment.from.x)
  val dy = math.abs(segment.to.y - segment.from.y)
  dx == 0 || dy == 0 || dx == dy
