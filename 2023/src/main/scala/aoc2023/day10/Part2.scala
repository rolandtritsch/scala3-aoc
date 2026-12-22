package aoc2023.day10

/** Count the tiles enclosed by the main loop. */
def part2(maze: Maze): Int =
  val loopTiles = maze.loop.toSet
  val crossings = verticalCrossings(maze.loop)
  val positions =
    for
      row <- 0 until maze.rows
      column <- 0 until maze.columns
    yield Position(row, column)
  positions.count { position =>
    !loopTiles.contains(position) && crossings.getOrElse(position.row, Seq.empty)
      .count(_ < position.column) % 2 == 1
  }
end part2

/** Columns of vertical loop edges crossing the horizontal scanline just below each row. A tile in
  * that row is enclosed when an odd number of those edges lie to its left.
  */
private def verticalCrossings(loop: Seq[Position]): Map[Int, Seq[Int]] = loop.headOption match
  case None        => Map.empty
  case Some(first) =>
    val following = loop.drop(1) :+ first
    loop.zip(following).collect {
      case (from, to) if from.column == to.column && math.abs(from.row - to.row) == 1 =>
        (math.min(from.row, to.row), from.column)
    }.groupMap(_._1)(_._2)
end verticalCrossings
