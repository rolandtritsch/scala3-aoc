package aoc2017.day25

/** A state's two branches, one for tape value 0 and one for tape value 1. */
final case class StateRules(onZero: Rule, onOne: Rule)
