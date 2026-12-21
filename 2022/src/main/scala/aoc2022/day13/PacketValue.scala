package aoc2022.day13

/** One value inside a packet: an integer or a nested list of values. */
enum PacketValue:
  case Integer(number: Int)
  case Nested(items: Seq[PacketValue])
end PacketValue
