package aoc2026.day07

/** One linear equation over location coordinates: the weighted sum of `terms` equals `rhs`. */
final case class Equation(terms: Map[LocationName, Fraction], rhs: ExactPosition)
