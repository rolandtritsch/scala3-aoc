package aoc2026.day12

/** A doorway on the outer boundary of a region.
  *
  * `index` counts tile rows for `Left`/`Right` ports and tile columns for `Up`/`Down` ports within
  * the region, starting from zero.
  */
final case class Port(side: Side, index: Long)
end Port
