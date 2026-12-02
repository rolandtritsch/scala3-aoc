package aoc2018.day15

/** The final state of a completed battle, before any outcome is derived from it. */
final case class Battle(completedRounds: Int, survivors: Seq[Fighter])
