package aoc2023.day16

/** Largest tile count energized over every edge-entry beam start. */
def part2(contraption: Contraption): Int = edgeBeams(contraption)
  .map(beam => energizedCount(contraption, Seq(beam))).maxOption.getOrElse(0)

/** Candidate beams entering from every edge tile and heading into the grid. */
private def edgeBeams(contraption: Contraption): Seq[Beam] =
  val top = (0 until contraption.columns).map(column => Beam(Position(0, column), Direction.Down))
  val bottom = (0 until contraption.columns)
    .map(column => Beam(Position(contraption.rows - 1, column), Direction.Up))
  val left = (0 until contraption.rows).map(row => Beam(Position(row, 0), Direction.Right))
  val right = (0 until contraption.rows)
    .map(row => Beam(Position(row, contraption.columns - 1), Direction.Left))
  top ++ bottom ++ left ++ right
end edgeBeams
