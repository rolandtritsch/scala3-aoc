package aoc2021.day18

import aoc2021.util.AocError

/** Sum every snailfish number in order and return the magnitude of the reduced total. */
def part1(numbers: Seq[SnailfishNumber]): Either[AocError, Long] = numbers match
  case Seq()         => Left(AocError.ValidationError("no snailfish numbers to add"))
  case first +: rest =>
    val total = rest.foldLeft(first)(add)
    Right(magnitude(total))
