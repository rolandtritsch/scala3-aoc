package aoc2022.day12

/** A validated heightmap with its start, goal, and elevation of every square. */
final case class Heightmap(
    rows: Int,
    columns: Int,
    heights: Map[Position, Height],
    start: Position,
    end: Position,
)

/** True when the position lies inside the heightmap bounds. */
def contains(heightmap: Heightmap, position: Position): Boolean = position.row >= 0 &&
  position.row < heightmap.rows && position.column >= 0 && position.column < heightmap.columns
