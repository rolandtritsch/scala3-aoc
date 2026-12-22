package aoc2023.day24

/** A linear equation `coefficients dot velocity = rhs` the rock's velocity must satisfy. */
private[day24] final case class VelocityEquation(coefficients: ExactVector, rhs: BigInt)
