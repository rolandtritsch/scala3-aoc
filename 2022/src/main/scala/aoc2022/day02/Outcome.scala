package aoc2022.day02

/** The outcome of one round from the player's perspective. */
enum Outcome:
  case Loss
  case Draw
  case Win
end Outcome

/** Score awarded for the given round outcome (loss 0, draw 3, win 6). */
def outcomeScore(outcome: Outcome): Int = outcome match
  case Outcome.Loss => 0
  case Outcome.Draw => 3
  case Outcome.Win  => 6

/** Outcome of a round where `response` plays against `opponent`. */
def outcome(opponent: Shape, response: Shape): Outcome =
  if response == opponent then Outcome.Draw
  else
    (opponent, response) match
      case (Shape.Rock, Shape.Paper) | (Shape.Paper, Shape.Scissors) |
        (Shape.Scissors, Shape.Rock) => Outcome.Win
      case _ => Outcome.Loss
end outcome
