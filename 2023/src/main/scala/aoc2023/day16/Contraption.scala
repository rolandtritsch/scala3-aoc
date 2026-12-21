package aoc2023.day16

/** A validated contraption with the tile at every coordinate. */
final case class Contraption(rows: Int, columns: Int, tiles: Map[Position, Tile])

/** True when the position lies inside the contraption bounds. */
def contains(contraption: Contraption, position: Position): Boolean = position.row >= 0 &&
  position.row < contraption.rows && position.column >= 0 && position.column < contraption.columns

/** The tile at a position, or None when it lies outside the contraption. */
def tileAt(contraption: Contraption, position: Position): Option[Tile] =
  if contains(contraption, position) then contraption.tiles.get(position) else None
