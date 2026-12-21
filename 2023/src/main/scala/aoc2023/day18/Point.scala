package aoc2023.day18

/** A lattice corner of the lagoon, where two straight trench segments meet. */
final case class Point(x: Long, y: Long)

/** The corner reached by digging `distance` metres from `point` in `direction`. */
def advance(point: Point, direction: Direction, distance: Long): Point =
  val (dx, dy) = delta(direction)
  Point(point.x + dx * distance, point.y + dy * distance)
