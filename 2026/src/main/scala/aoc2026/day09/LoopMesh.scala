package aoc2026.day09

/** Each non-obstruction cell indexed into positions, with its four directional neighbours. */
private[day09] final case class LoopMesh(
    positions: Vector[(Int, Int)],
    neighbours: Vector[Vector[Int]],
)
