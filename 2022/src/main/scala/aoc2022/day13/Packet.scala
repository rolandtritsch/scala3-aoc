package aoc2022.day13

/** A packet: per the puzzle statement, every packet is a list of values. */
final case class Packet(items: Seq[PacketValue])
