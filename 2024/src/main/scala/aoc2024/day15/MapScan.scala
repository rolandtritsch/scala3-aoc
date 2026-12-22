package aoc2024.day15

/** Partial scan of the map while collecting walls, boxes, and robot markers. */
private final case class MapScan(walls: Set[Position], boxes: Set[Position], robots: Seq[Position])
