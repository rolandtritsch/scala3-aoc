package aoc2020.day12

/** A point on the navigation grid, with east and north coordinates. */
final case class Position(east: Int, north: Int)

/** Shift a position by the given east and north deltas. */
def moved(position: Position, eastDelta: Int, northDelta: Int): Position =
  Position(position.east + eastDelta, position.north + northDelta)

/** Manhattan distance from the origin. */
def manhattanDistance(position: Position): Int = position.east.abs + position.north.abs
