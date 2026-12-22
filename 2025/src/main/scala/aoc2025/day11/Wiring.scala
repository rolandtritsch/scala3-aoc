package aoc2025.day11

/** The reactor wiring: each defined device mapped to its named outputs. */
final case class Wiring(links: Map[Device, Seq[Device]])
