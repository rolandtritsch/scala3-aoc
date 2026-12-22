package aoc2025.day02

/** 10 to the power `exponent`, for non-negative exponents. */
def powerOfTen(exponent: Int): Long = (1 to exponent).foldLeft(1L)((value, _) => value * 10)

/** IDs up to `maxValue` made by repeating a `blockLength`-digit block `repetitions` times. */
def repeatedIds(maxValue: Long, blockLength: Int, repetitions: Int): Seq[Long] =
  val scale = powerOfTen(blockLength)
  val firstPrefix = powerOfTen(blockLength - 1)
  val lastPrefix = scale - 1
  // Prefixes are consumed lazily so takeWhile stops as soon as an ID exceeds maxValue.
  (firstPrefix to lastPrefix).iterator.map(prefix => repeatBlock(prefix, scale, repetitions))
    .takeWhile(_ <= maxValue).toSeq
end repeatedIds

/** Build the ID obtained by appending a `blockLength`-digit block `repetitions` times. */
private def repeatBlock(prefix: Long, scale: Long, repetitions: Int): Long = (1 to repetitions)
  .foldLeft(0L)((value, _) => value * scale + prefix)
