package aoc2021.day16

/** Add up the version numbers of every packet in the decoded transmission. */
def part1(packet: Packet): Int = versionSum(packet)

/** The version sum of one packet and every packet nested inside it. */
private def versionSum(packet: Packet): Int = packet match
  case Packet.Literal(version, _)            => versionValue(version)
  case Packet.Operator(version, _, children) => versionValue(version) + children.map(versionSum).sum
