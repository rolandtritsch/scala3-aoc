package aoc2021.day16

/** Evaluate the expression represented by the outermost decoded packet. */
def part2(packet: Packet): BigInt = packetValue(packet)

/** The value of one packet, recursively evaluating an operator's sub-packets. */
private def packetValue(packet: Packet): BigInt = packet match
  case Packet.Literal(_, value)                => value
  case Packet.Operator(_, operation, children) =>
    val values = children.map(packetValue)
    operation match
      case OperatorType.Sum         => values.sum
      case OperatorType.Product     => values.product
      case OperatorType.Minimum     => values.min
      case OperatorType.Maximum     => values.max
      case OperatorType.GreaterThan => binaryComparison(values, _ > _)
      case OperatorType.LessThan    => binaryComparison(values, _ < _)
      case OperatorType.EqualTo     => binaryComparison(values, _ == _)
end packetValue

/** The 1-or-0 result of a comparisons operator; the parser guarantees two sub-packets. */
private def binaryComparison(values: Seq[BigInt], test: (BigInt, BigInt) => Boolean): BigInt =
  values match
    case Seq(first, second) => if test(first, second) then BigInt(1) else BigInt(0)
    case _                  => BigInt(0)
