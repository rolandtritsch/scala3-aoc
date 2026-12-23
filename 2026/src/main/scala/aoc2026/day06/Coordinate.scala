package aoc2026.day06

/** A coordinate on the oriented airfield grid. */
final case class Coordinate(x: Int, y: Int)

/** The coordinate reached by moving `origin` by `offset`. */
def offsetCoordinate(origin: Coordinate, offset: Coordinate): Coordinate =
  Coordinate(origin.x + offset.x, origin.y + offset.y)

/** The move from `origin` to `target`. */
def coordinateOffset(origin: Coordinate, target: Coordinate): Coordinate =
  Coordinate(target.x - origin.x, target.y - origin.y)
