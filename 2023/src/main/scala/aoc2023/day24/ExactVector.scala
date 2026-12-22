package aoc2023.day24

/** An exact integer vector; coordinate cross products overflow `Long` for the puzzle input. */
private[day24] final case class ExactVector(x: BigInt, y: BigInt, z: BigInt)
