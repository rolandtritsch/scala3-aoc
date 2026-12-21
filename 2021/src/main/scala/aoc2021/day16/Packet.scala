package aoc2021.day16

/** A decoded BITS packet: its version and either a literal value or its sub-packets. */
enum Packet:
  /** A type-4 literal value packet. */
  case Literal(version: Version, value: BigInt)

  /** An operator packet carrying its operation and the sub-packets it contains. */
  case Operator(version: Version, operation: OperatorType, children: Seq[Packet])
end Packet
