package aoc2023.day23

/** A validated hiking map with its start, goal, and tile at every coordinate. */
final case class TrailMap(
    rows: Int,
    columns: Int,
    tiles: Map[Position, Tile],
    start: Position,
    goal: Position,
)

/** True when the position lies inside the map bounds. */
def contains(map: TrailMap, position: Position): Boolean = position.row >= 0 &&
  position.row < map.rows && position.column >= 0 && position.column < map.columns

/** The tile at a position, or None when it lies outside the map. */
def tileAt(map: TrailMap, position: Position): Option[Tile] =
  if contains(map, position) then map.tiles.get(position) else None

/** True when the position is inside the map and is not forest. */
def isOpen(map: TrailMap, position: Position): Boolean = tileAt(map, position).exists {
  case Tile.Wall                 => false
  case Tile.Path | Tile.Slope(_) => true
}
