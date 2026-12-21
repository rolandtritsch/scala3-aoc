package aoc2023.day19

/** An inclusive range of possible rating values for one category. */
private[day19] case class RatingRange(low: Long, high: Long):
  def isEmpty: Boolean = low > high

  def size: Long = if isEmpty then 0L else high - low + 1L
end RatingRange
