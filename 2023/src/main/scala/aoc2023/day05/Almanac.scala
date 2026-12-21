package aoc2023.day05

/** The parsed almanac: initial seed numbers and their ordered conversion maps. */
final case class Almanac(seeds: Seq[Long], maps: Seq[CategoryMap])

/** Trace a seed number through every map to its final location. */
def locationOf(almanac: Almanac, seed: Long): Long = almanac.maps
  .foldLeft(seed)((value, categoryMap) => convert(categoryMap, value))
