package aoc2025.day02

/** Sum the invalid product IDs in the ranges that consist of a digit sequence repeated twice. */
def part1(ranges: Seq[IdRange]): Long =
  val maxId = ranges.map(_.end).maxOption.fold(0L)(identity)
  doubleRepeatedIds(maxId).filter(id => ranges.exists(range => contains(range, id))).sum

/** Every decimal ID up to `maxValue` formed by repeating a digit sequence exactly twice. */
private def doubleRepeatedIds(maxValue: Long): Seq[Long] =
  val maxBlockLength = maxValue.toString.length / 2
  (1 to maxBlockLength).flatMap { blockLength =>
    val scale = powerOfTen(blockLength)
    val firstPrefix = powerOfTen(blockLength - 1)
    val lastPrefix = scale - 1
    (firstPrefix to lastPrefix).iterator.map(prefix => prefix * scale + prefix)
      .takeWhile(_ <= maxValue).toSeq
  }
end doubleRepeatedIds

/** 10 to the power `exponent`, for non-negative exponents. */
private def powerOfTen(exponent: Int): Long = (1 to exponent).foldLeft(1L)((value, _) => value * 10)
