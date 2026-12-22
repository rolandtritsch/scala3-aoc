package aoc2024.day06

/** All parsed map rows and guard markers. */
private final case class ParsedGrid(cells: Seq[Seq[Cell]], guards: Seq[Guard])
