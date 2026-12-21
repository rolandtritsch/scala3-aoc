package aoc2023.day05

/** One `from-to` conversion map and its converted source ranges. */
final case class CategoryMap(from: Category, to: Category, ranges: Seq[MappingRange])

/** Convert one source value through this map, leaving unmapped values unchanged. */
def convert(categoryMap: CategoryMap, source: Long): Long = categoryMap.ranges
  .find(range => covers(range, source)) match
  case Some(range) => mapSource(range, source)
  case None        => source
