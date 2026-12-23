package aoc2026.day11

/** Number of location IDs whose software run returns the item number of pi.
  *
  * Each instruction is an affine bijection on the accumulator where it runs, so working backwards
  * from the target maps a set of after-values to a set of before-values: the condition splits the
  * preimages into the unchanged values whose condition fails and the inverse-mapped values whose
  * condition holds. Starting from the single target value, the preimage set stays a union of
  * integer ranges; ranges are normalized (sorted, merged) after every instruction, and the answer
  * is the total number of integers they cover.
  */
def part2(software: Software): Long = software.instructions
  .foldRight(Seq(IntRange(piItemNumber, piItemNumber)))(preimages)
  .map(range => range.hi - range.lo + 1).sum

/** A non-empty inclusive range of location IDs. */
private final case class IntRange(lo: Long, hi: Long)

/** Every accumulator value before one instruction that reaches a value in `after`. */
private def preimages(instruction: Instruction, after: Seq[IntRange]): Seq[IntRange] =
  instruction match
    case Instruction.Add(amount, condition) =>
      inverse(after, condition, slope = 1, offset = -amount)
    case Instruction.SubtractFrom(value, condition) =>
      inverse(after, condition, slope = -1, offset = value)
end preimages

/** Invert one instruction, splitting on the optional condition checked against the before-value. */
private def inverse(
    after: Seq[IntRange],
    condition: Option[Condition],
    slope: Int,
    offset: Long,
): Seq[IntRange] = condition match
  case None                            => mapRanges(after, slope, offset)
  case Some(Condition.LessThan(limit)) => normalize(
      clip(after, Some(limit), None) ++ clip(mapRanges(after, slope, offset), None, Some(limit - 1))
    )
  case Some(Condition.GreaterThan(limit)) => normalize(
      clip(after, None, Some(limit)) ++ clip(mapRanges(after, slope, offset), Some(limit + 1), None)
    )
end inverse

/** Map ranges through `slope * x + offset`, preserving the non-empty-range invariant. */
private def mapRanges(ranges: Seq[IntRange], slope: Int, offset: Long): Seq[IntRange] =
  val mapped = ranges.map { range =>
    if slope == 1 then IntRange(range.lo + offset, range.hi + offset)
    else IntRange(offset - range.hi, offset - range.lo)
  }
  normalize(mapped)
end mapRanges

/** Keep only the integers within the given inclusive bounds. */
private def clip(ranges: Seq[IntRange], lower: Option[Long], upper: Option[Long]): Seq[IntRange] =
  ranges.flatMap { range =>
    val lo = lower.fold(range.lo)(bound => math.max(range.lo, bound))
    val hi = upper.fold(range.hi)(bound => math.min(range.hi, bound))
    Option.when(lo <= hi)(IntRange(lo, hi))
  }
end clip

/** Sort ranges and merge those that overlap or touch. */
private def normalize(ranges: Seq[IntRange]): Seq[IntRange] = ranges.sortBy(_.lo)
  .foldLeft(Vector.empty[IntRange]) { (merged, range) =>
    merged.lastOption match
      case Some(previous) if range.lo <= previous.hi + 1 =>
        merged.updated(merged.length - 1, IntRange(previous.lo, math.max(previous.hi, range.hi)))
      case _ => merged :+ range
  }
end normalize
