package aoc2024.day13

/** Tokens the arcade charges for one press of a machine's A button. */
val CostPerA: Long = 3

/** Tokens the arcade charges for one press of a machine's B button. */
val CostPerB: Long = 1

/** How many times each of a machine's buttons is pressed. */
final case class Presses(a: Long, b: Long)

/** Tokens spent on a set of press counts. */
def tokenCost(presses: Presses): Long = presses.a * CostPerA + presses.b * CostPerB
