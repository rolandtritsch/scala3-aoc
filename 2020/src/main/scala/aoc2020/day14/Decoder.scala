package aoc2020.day14

/** Part Two machine state: the most recently set mask and every memory cell written so far. */
private final case class Decoder(mask: Option[Mask], memory: Map[Long, Long])
