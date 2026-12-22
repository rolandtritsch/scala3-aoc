package aoc2025.day02

/** Sum the invalid product IDs in the ranges that repeat a digit sequence at least twice. */
def part2(ranges: Seq[IdRange]): Long =
  val maxId = ranges.map(_.end).maxOption.fold(0L)(identity)
  repeatedAtLeastTwiceIds(maxId).filter(id => ranges.exists(range => contains(range, id))).sum

/** Every decimal ID up to `maxValue` formed by repeating some digit block at least twice. */
private def repeatedAtLeastTwiceIds(maxValue: Long): Seq[Long] =
  val maxDigits = maxValue.toString.length
  (2 to maxDigits).flatMap { totalDigits =>
    (1 to totalDigits / 2).withFilter(blockLength => totalDigits % blockLength == 0)
      .flatMap(blockLength => repeatedIds(maxValue, blockLength, totalDigits / blockLength))
  }.distinct
end repeatedAtLeastTwiceIds
