package aoc2022.day22

/** The validated board tiles keyed by position, plus the leftmost open top-row start.
  *
  * Uses an immutable `Map` for O(1) tile lookup while following the path and scanning for
  * wraparound edges.
  */
final case class Board(tiles: Map[Position, Tile], start: Position)
end Board
