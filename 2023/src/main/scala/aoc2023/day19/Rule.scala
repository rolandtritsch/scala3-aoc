package aoc2023.day19

/** One workflow rule: an optional condition and the destination when it matches. */
case class Rule(condition: Option[Condition], destination: Destination)
