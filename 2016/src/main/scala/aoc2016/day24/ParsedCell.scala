package aoc2016.day24

/** A parsed tile together with the landmark it introduces, if any. */
private final case class ParsedCell(cell: Cell, landmark: Option[Landmark])
