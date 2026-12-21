package aoc2023.day17

/** A validated heat-loss map with the heat loss of entering the block at every coordinate. */
final case class HeatMap(rows: Int, columns: Int, losses: Map[Position, Int])

/** True when the position lies inside the heat-loss map bounds. */
def contains(heatMap: HeatMap, position: Position): Boolean = position.row >= 0 &&
  position.row < heatMap.rows && position.column >= 0 && position.column < heatMap.columns

/** The heat loss of entering the block at a position, or None outside the map. */
def lossAt(heatMap: HeatMap, position: Position): Option[Int] =
  if contains(heatMap, position) then heatMap.losses.get(position) else None

/** The destination block, reached at the bottom-right corner of the map. */
def goalPosition(heatMap: HeatMap): Position = Position(heatMap.rows - 1, heatMap.columns - 1)
