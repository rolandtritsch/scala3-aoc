package aoc2023.day10

/** Steps along the loop from S to the farthest loop tile. */
def part1(maze: Maze): Int =
  val loopLength = maze.loop.length
  maze.loop.indices.map(index => math.min(index, loopLength - index)).maxOption.getOrElse(0)
