package aoc2026.day07

/** A pair of coordinates on the map. */
final case class Position(x: Int, y: Int)

/** The location reached by going the given offset from a known position. */
def offsetPosition(position: Position, offset: Offset): Position =
  Position(position.x + offset.dx, position.y + offset.dy)

/** The location an offset started from, given the destination and the offset. */
def unoffsetPosition(position: Position, offset: Offset): Position =
  Position(position.x - offset.dx, position.y - offset.dy)

/** The exact halfway point between two positions, or `None` when it is not integral. */
def midpoint(first: Position, second: Position): Option[Position] =
  val sumX = first.x.toLong + second.x.toLong
  val sumY = first.y.toLong + second.y.toLong
  Option.when(sumX % 2 == 0 && sumY % 2 == 0)(Position((sumX / 2).toInt, (sumY / 2).toInt))

/** The other endpoint of a segment from a known midpoint and endpoint. */
def oppositeEndpoint(midpoint: Position, endpoint: Position): Position =
  Position(2 * midpoint.x - endpoint.x, 2 * midpoint.y - endpoint.y)
