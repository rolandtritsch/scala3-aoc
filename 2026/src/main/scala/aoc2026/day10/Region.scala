package aoc2026.day10

/** One isolated group of robots: its rectangular tile grid and start positions. */
final case class Region(
    tiles: Vector[Vector[Tile]],
    robots: Vector[Position],
    shelters: Vector[Position],
)
end Region
