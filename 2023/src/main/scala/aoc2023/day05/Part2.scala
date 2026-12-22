package aoc2023.day05

import aoc2023.util.AocError

/** Lowest final location reached by any seed in the initial seed ranges. */
def part2(almanac: Almanac): Either[AocError, Long] = seedRanges(almanac.seeds).map(ranges =>
  almanac.maps.foldLeft(ranges)((current, categoryMap) =>
    current.flatMap(range => mapRange(categoryMap, range))
  ).map(_.start).min
)

/** Pair consecutive seed numbers into half-open ranges of start and length. */
def seedRanges(seeds: Seq[Long]): Either[AocError, Seq[ValueRange]] = seeds.grouped(2)
  .foldLeft[Either[AocError, Seq[ValueRange]]](Right(Seq.empty)) {
    case (acc, Seq(start, length)) if start <= Long.MaxValue - length =>
      acc.map(ranges => ranges :+ ValueRange(start, start + length))
    case (_, Seq(_, _)) => Left(AocError.ValidationError("Day05 seed range overflows a Long"))
    case (_, _) => Left(AocError.ValidationError("Day05 seeds line has an odd number of values"))
  }
end seedRanges

/** Map one half-open value range through a category map, splitting at range boundaries. */
private def mapRange(categoryMap: CategoryMap, range: ValueRange): Seq[ValueRange] =
  val sorted = categoryMap.ranges.sortBy(_.sourceStart)
  val (cursor, mapped) = sorted
    .foldLeft((range.start, Seq.empty[ValueRange])) { (state, mappingRange) =>
      val (cursor, mapped) = state
      val sourceEnd = mappingRange.sourceStart + mappingRange.length
      if cursor >= range.end || sourceEnd <= cursor || mappingRange.sourceStart >= range.end then
        (cursor, mapped)
      else
        val withGap =
          if cursor < mappingRange.sourceStart then
            mapped :+ ValueRange(cursor, mappingRange.sourceStart)
          else mapped
        val overlapStart = cursor.max(mappingRange.sourceStart)
        val overlapEnd = range.end.min(sourceEnd)
        val destinationStart = mappingRange.destinationStart +
          (overlapStart - mappingRange.sourceStart)
        val destinationEnd = mappingRange.destinationStart + (overlapEnd - mappingRange.sourceStart)
        (overlapEnd, withGap :+ ValueRange(destinationStart, destinationEnd))
    }
  if cursor < range.end then mapped :+ ValueRange(cursor, range.end) else mapped
end mapRange
