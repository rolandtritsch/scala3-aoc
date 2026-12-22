package aoc2025.day05

/** An inclusive range of fresh ingredient IDs. */
final case class IngredientRange(start: Long, end: Long)

/** Whether `id` falls within the inclusive range. */
def contains(range: IngredientRange, id: Long): Boolean = id >= range.start && id <= range.end
