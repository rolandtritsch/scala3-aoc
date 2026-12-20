package aoc2020.day20

/** A non-empty run of lines forming one tile, with its 1-based starting line number. */
private final case class Block(startLine: Int, lines: Seq[String])
