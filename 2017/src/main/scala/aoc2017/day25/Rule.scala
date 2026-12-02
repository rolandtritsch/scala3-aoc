package aoc2017.day25

/** One branch of a state: the action taken when the cursor reads a given tape value. */
final case class Rule(write: Int, move: Direction, next: Char)
