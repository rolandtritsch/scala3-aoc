package aoc2022.day02

/** Total score when the guide's second column names the outcome to achieve. */
def part2(input: Input): Int = input.rounds.map(round =>
  roundScore(round.opponent, shapeForOutcome(round.opponent, targetOutcome(round.strategy)))
).sum

/** Part 2 reads the second column as the outcome the round must end in. */
private def targetOutcome(strategy: Strategy): Outcome = strategy match
  case Strategy.X => Outcome.Loss
  case Strategy.Y => Outcome.Draw
  case Strategy.Z => Outcome.Win

/** The shape ending a round against `opponent` in the requested `outcome`. */
private def shapeForOutcome(opponent: Shape, outcome: Outcome): Shape = (opponent, outcome) match
  case (shape, Outcome.Draw)          => shape
  case (Shape.Rock, Outcome.Win)      => Shape.Paper
  case (Shape.Paper, Outcome.Win)     => Shape.Scissors
  case (Shape.Scissors, Outcome.Win)  => Shape.Rock
  case (Shape.Rock, Outcome.Loss)     => Shape.Scissors
  case (Shape.Paper, Outcome.Loss)    => Shape.Rock
  case (Shape.Scissors, Outcome.Loss) => Shape.Paper
end shapeForOutcome
