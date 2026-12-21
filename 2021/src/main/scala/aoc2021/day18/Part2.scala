package aoc2021.day18

import aoc2021.util.AocError

/** Largest magnitude obtainable by adding any ordered pair of two different numbers. */
def part2(numbers: Seq[SnailfishNumber]): Either[AocError, Long] =
  if numbers.length < 2 then
    Left(AocError.ValidationError("need at least two snailfish numbers to pair"))
  else
    val magnitudes =
      for
        (left, i) <- numbers.zipWithIndex
        (right, j) <- numbers.zipWithIndex if i != j
      yield magnitude(add(left, right))
    Right(magnitudes.max)
end part2
