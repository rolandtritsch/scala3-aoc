package aoc2022.day13

/** Outcome of comparing a left packet value against a right one. */
enum Comparison:
  case LeftSmaller
  case RightSmaller
  case Equal
end Comparison

/** Compare two packet values using the puzzle's recursive ordering rules. */
def compare(left: PacketValue, right: PacketValue): Comparison = (left, right) match
  case (PacketValue.Integer(l), PacketValue.Integer(r)) =>
    if l < r then Comparison.LeftSmaller
    else if l > r then Comparison.RightSmaller
    else Comparison.Equal
  case (PacketValue.Nested(l), PacketValue.Nested(r))  => compareLists(l, r)
  case (PacketValue.Integer(l), PacketValue.Nested(_)) =>
    compare(PacketValue.Nested(Seq(PacketValue.Integer(l))), right)
  case (PacketValue.Nested(_), PacketValue.Integer(r)) =>
    compare(left, PacketValue.Nested(Seq(PacketValue.Integer(r))))
end compare

/** Compare two packets through their top-level item lists. */
def comparePackets(left: Packet, right: Packet): Comparison = compareLists(left.items, right.items)

/** Compare two lists item by item; the shorter list wins once the shared items tie. */
private def compareLists(left: Seq[PacketValue], right: Seq[PacketValue]): Comparison =
  val byLength =
    if left.length < right.length then Comparison.LeftSmaller
    else if left.length > right.length then Comparison.RightSmaller
    else Comparison.Equal
  left.iterator.zip(right.iterator).map(compare).find(_ != Comparison.Equal).getOrElse(byLength)
end compareLists
