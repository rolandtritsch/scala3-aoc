package aoc2022.day02

/** One round: what the opponent plays and the guide's encrypted second column. */
final case class Round(opponent: Shape, strategy: Strategy)
end Round

/** Score for one round: the shape's own score plus the outcome score. */
def roundScore(opponent: Shape, response: Shape): Int = shapeScore(response) +
  outcomeScore(outcome(opponent, response))
