package aoc2026.day06

/** Each light's axis indices in the grid's own frame, before the grid is oriented. */
final case class Layout(positions: Map[LightId, Coordinate])
