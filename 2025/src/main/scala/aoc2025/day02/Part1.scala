package aoc2025.day02

/** Sum the invalid product IDs in the ranges that consist of a digit sequence repeated twice. */
def part1(ranges: Seq[IdRange]): Long =
  val maxId = ranges.map(_.end).maxOption.fold(0L)(identity)
  val maxBlockLength = maxId.toString.length / 2
  (1 to maxBlockLength).flatMap(blockLength => repeatedIds(maxId, blockLength, 2))
    .filter(id => ranges.exists(range => contains(range, id))).sum
