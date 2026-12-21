package aoc2021.day22

/** An inclusive integer interval along one axis. */
final case class AxisRange(lo: Int, hi: Int):

  /** The overlap of this range with `other`, or None when they are disjoint. */
  def intersect(other: AxisRange): Option[AxisRange] =
    val low = math.max(lo, other.lo)
    val high = math.min(hi, other.hi)
    Option.when(low <= high)(AxisRange(low, high))

end AxisRange
