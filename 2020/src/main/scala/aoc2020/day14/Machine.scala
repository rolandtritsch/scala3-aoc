package aoc2020.day14

/** Part One machine state: the most recently set mask and every written memory cell. */
private final case class Machine(mask: Option[Mask], memory: Map[Long, Long])
