package aoc2021.day18

/** A snailfish number: a regular value or an ordered pair of two snailfish numbers. */
enum SnailfishNumber:
  case Regular(value: Int)
  case Pair(left: SnailfishNumber, right: SnailfishNumber)
end SnailfishNumber
