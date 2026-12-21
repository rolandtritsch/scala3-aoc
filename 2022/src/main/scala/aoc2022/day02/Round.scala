package aoc2022.day02

/** One round: what the opponent plays and what the guide recommends playing. */
final case class Round(opponent: Shape, response: Shape)
end Round

/** Score for one round: the shape's own score plus the outcome score. */
def roundScore(opponent: Shape, response: Shape): Int = shapeScore(response) +
  outcomeScore(outcome(opponent, response))
