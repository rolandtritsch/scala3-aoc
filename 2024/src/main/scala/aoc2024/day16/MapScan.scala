package aoc2024.day16

/** The walls, start markers, and end markers found while scanning the maze rows. */
final case class MapScan(walls: Set[Position], starts: Seq[Position], ends: Seq[Position])
