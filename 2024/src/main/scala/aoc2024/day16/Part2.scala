package aoc2024.day16

/** Number of tiles on at least one lowest-score path from S to E, or `None` when E is unreachable.
  */
def part2(maze: Maze): Option[Int] =
  val start = ReindeerState(maze.start, Direction.East)
  val forward = shortestDistances(maze, Seq(start), transitions)
  bestScore(maze, forward).map { score =>
    val backward = shortestDistances(maze, endStates(maze), reverseTransitions)
    openPositions(maze).count(position => onBestPath(position, forward, backward, score))
  }
end part2

/** Every reindeer state standing on the end tile, one per facing. */
private def endStates(maze: Maze): Seq[ReindeerState] = Direction.values.toSeq
  .map(direction => ReindeerState(maze.end, direction))

/** The lowest score with which any end-tile state can be reached, or `None` when unreachable. */
private def bestScore(maze: Maze, forward: Map[ReindeerState, Int]): Option[Int] = endStates(maze)
  .flatMap(forward.get).minOption

/** Every non-wall position in the maze grid. */
private def openPositions(maze: Maze): Seq[Position] =
  val positions =
    for
      row <- 0 until maze.height
      col <- 0 until maze.width
      position = Position(row, col) if isOpen(maze, position)
    yield position
  positions
end openPositions

/** Whether some facing at `position` lies on a path whose total score equals `best`. */
private def onBestPath(
    position: Position,
    forward: Map[ReindeerState, Int],
    backward: Map[ReindeerState, Int],
    best: Int,
): Boolean = Direction.values.exists { direction =>
  val state = ReindeerState(position, direction)
  forward.get(state).exists(from => backward.get(state).exists(to => from + to == best))
}
end onBestPath
