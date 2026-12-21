package aoc2020.day24

/** Axial coordinates of a hexagonal tile; the reference tile is `(0, 0)`. */
final case class Coordinate(q: Int, r: Int)

/** The neighbouring tile one step in `direction` from `coordinate`. */
private[day24] def move(coordinate: Coordinate, direction: Direction): Coordinate = direction match
  case Direction.East      => Coordinate(coordinate.q + 1, coordinate.r - 1)
  case Direction.SouthEast => Coordinate(coordinate.q, coordinate.r - 1)
  case Direction.SouthWest => Coordinate(coordinate.q - 1, coordinate.r)
  case Direction.West      => Coordinate(coordinate.q - 1, coordinate.r + 1)
  case Direction.NorthWest => Coordinate(coordinate.q, coordinate.r + 1)
  case Direction.NorthEast => Coordinate(coordinate.q + 1, coordinate.r)
end move

/** The six tiles directly adjacent to `coordinate`. */
private[day24] def neighbours(coordinate: Coordinate): Seq[Coordinate] = Direction.values.toSeq
  .map(move(coordinate, _))
