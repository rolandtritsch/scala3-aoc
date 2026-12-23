package aoc2025.day10

/** Scaled affine expressions for every basis variable in terms of the free variables. */
private final case class JoltageModel(
    freeBounds: Vector[Int],
    pNumerator: Vector[Long],
    qNumerator: Vector[Vector[Long]],
    denominator: Long,
)
