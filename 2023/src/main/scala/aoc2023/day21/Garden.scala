package aoc2023.day21

/** A validated garden map with its starting plot. */
final case class Garden(rows: Int, columns: Int, tiles: Map[Position, Tile], start: Position)

/** The tile at a position, or None when it lies outside the map. */
def tileAt(garden: Garden, position: Position): Option[Tile] =
  if position.row >= 0 && position.row < garden.rows && position.column >= 0 &&
    position.column < garden.columns
  then garden.tiles.get(position)
  else None

/** True when the position is an in-bounds garden plot. */
def isPlot(garden: Garden, position: Position): Boolean = tileAt(garden, position)
  .contains(Tile.Plot)
