package aoc2022.day02

/** Total score following the guide as written: the second column is the shape we play. */
def part1(input: Input): Int = input.rounds
  .map(round => roundScore(round.opponent, responseShape(round.strategy))).sum

/** Part 1 reads the second column as the shape recommended for us to play. */
private def responseShape(strategy: Strategy): Shape = strategy match
  case Strategy.X => Shape.Rock
  case Strategy.Y => Shape.Paper
  case Strategy.Z => Shape.Scissors
