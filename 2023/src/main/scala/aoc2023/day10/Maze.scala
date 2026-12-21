package aoc2023.day10

/** A validated pipe maze with the main loop traced in traversal order starting at S. */
final case class Maze(rows: Int, columns: Int, tiles: Map[Position, Pipe], loop: Seq[Position])

/** True when the position lies inside the maze bounds. */
def contains(maze: Maze, position: Position): Boolean = position.row >= 0 &&
  position.row < maze.rows && position.column >= 0 && position.column < maze.columns

/** The pipe at a position, or None when it lies outside the maze. */
def tileAt(maze: Maze, position: Position): Option[Pipe] =
  if contains(maze, position) then maze.tiles.get(position) else None
