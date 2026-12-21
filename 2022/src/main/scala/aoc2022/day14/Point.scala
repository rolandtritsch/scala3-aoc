package aoc2022.day14

/** A cave coordinate: x grows right, y grows down. */
final case class Point(x: Int, y: Int)

/** Human-readable coordinate for error messages. */
def pointText(point: Point): String = s"(${point.x},${point.y})"
