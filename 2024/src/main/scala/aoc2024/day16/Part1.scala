package aoc2024.day16

/** Lowest possible score for a reindeer to travel from S to E, or `None` when E is unreachable. */
def part1(maze: Maze): Option[Int] =
  val start = ReindeerState(maze.start, Direction.East)
  val distances = shortestDistances(maze, Seq(start), transitions)
  Direction.values.toSeq.flatMap(direction => distances.get(ReindeerState(maze.end, direction)))
    .minOption
