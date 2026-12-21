package aoc2022.day13

/** Sum the one-based indices of the pairs that are already in the right order. */
def part1(input: Input): Int = input.pairs.zipWithIndex.collect {
  case (pair, index) if comparePackets(pair.left, pair.right) == Comparison.LeftSmaller => index + 1
}.sum
