package aoc2016.day24

/** A parsed row: its open/wall cells and any numbered landmarks found on it. */
private final case class Row(cells: Vector[Cell], landmarks: Vector[Landmark])
