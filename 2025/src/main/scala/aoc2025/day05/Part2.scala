package aoc2025.day05

/** Count every ingredient ID covered by at least one fresh range. */
def part2(database: Database): Long =
  val merged = mergeRanges(database.ranges)
  merged.map(range => range.end - range.start + 1).sum

/** Merge overlapping inclusive ranges into disjoint sorted ranges. */
private def mergeRanges(ranges: Seq[IngredientRange]): Seq[IngredientRange] = ranges
  .sortBy(range => (range.start, range.end))
  .foldLeft(Seq.empty[IngredientRange]) { case (merged, current) =>
    merged match
      case init :+ last if current.start <= last.end =>
        init :+ IngredientRange(last.start, last.end.max(current.end))
      case _ => merged :+ current
  }
end mergeRanges
