package aoc2020.day09

/** Find the contiguous range of at least two numbers summing to the first invalid number and return
  * the sum of its smallest and largest values.
  */
def part2(input: Input): Option[Long] = firstInvalid(input.numbers, preambleLength)
  .flatMap(invalid => weakness(input.numbers, xmasNumberValue(invalid)))

/** For non-negative numbers, add the smallest and largest value of a contiguous range of at least
  * two numbers summing to `target`; `None` when no such range exists.
  */
def weakness(numbers: Seq[XmasNumber], target: Long): Option[Long] =
  val values = numbers.map(xmasNumberValue).toIndexedSeq
  findRange(values, target).map(range => range.min + range.max)

/** Find the first contiguous range of at least two values summing to `target`. `IndexedSeq` keeps
  * both sliding-window ends O(1) to index.
  */
private def findRange(values: IndexedSeq[Long], target: Long): Option[IndexedSeq[Long]] =
  // Values are non-negative, so extending right only grows the sum and moving left only shrinks it.
  @scala.annotation.tailrec
  def loop(left: Int, right: Int, sum: Long): Option[IndexedSeq[Long]] =
    if sum == target && right - left >= 2 then Some(values.slice(left, right))
    else if sum > target && left < right then loop(left + 1, right, sum - values(left))
    else if right >= values.length then None
    else loop(left, right + 1, sum + values(right))
  loop(0, 0, 0L)
end findRange
