package aoc2022.day13

/** Sort every packet together with the two divider packets and multiply their positions. */
def part2(input: Input): Int =
  val dividers = Seq(
    Packet(Seq(PacketValue.Nested(Seq(PacketValue.Integer(2))))),
    Packet(Seq(PacketValue.Nested(Seq(PacketValue.Integer(6))))),
  )
  val packets = input.pairs.flatMap(pair => Seq(pair.left, pair.right)) ++ dividers
  val ordered = packets
    .sortWith((left, right) => comparePackets(left, right) == Comparison.LeftSmaller)
  val positions = dividers.map { divider =>
    ordered.indexWhere(packet => comparePackets(packet, divider) == Comparison.Equal) + 1
  }
  positions.product
end part2
