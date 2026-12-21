package aoc2022.day02

/** Total score following the guide as written: response is the shape we play. */
def part1(input: Input): Int = input.rounds.map(round => roundScore(round.opponent, round.response))
  .sum
