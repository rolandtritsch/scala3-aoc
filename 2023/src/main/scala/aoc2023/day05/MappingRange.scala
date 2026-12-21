package aoc2023.day05

/** One converted range: `length` source values starting at `sourceStart` map onto destinations
  * starting at `destinationStart`.
  */
final case class MappingRange(destinationStart: Long, sourceStart: Long, length: Long)

/** Whether this range covers the given source value. */
def covers(range: MappingRange, source: Long): Boolean = source >= range.sourceStart &&
  source < range.sourceStart + range.length

/** The destination of a source value covered by this range. */
def mapSource(range: MappingRange, source: Long): Long = range.destinationStart +
  (source - range.sourceStart)
