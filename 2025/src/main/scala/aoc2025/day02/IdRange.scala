package aoc2025.day02

/** An inclusive range of product IDs to inspect for invalid values. */
final case class IdRange(start: Long, end: Long)

/** Whether `id` lies within the inclusive range. */
def contains(range: IdRange, id: Long): Boolean = id >= range.start && id <= range.end
