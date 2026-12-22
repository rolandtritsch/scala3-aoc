package aoc2024.day20

/** The cells, start markers, and end markers found on one map row. */
final case class ParsedRow(cells: Seq[Cell], starts: Seq[Position], ends: Seq[Position])
