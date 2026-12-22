package aoc2024.day06

/** One parsed map row: its cells and any guard markers found on it. */
private final case class ParsedRow(cells: Seq[Cell], guards: Seq[Guard])
