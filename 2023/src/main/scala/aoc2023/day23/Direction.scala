package aoc2023.day23

enum Direction:
  case Up, Down, Left, Right
end Direction

/** The row and column change for one step in the given direction. */
def delta(direction: Direction): (Int, Int) = direction match
  case Direction.Up    => (-1, 0)
  case Direction.Down  => (1, 0)
  case Direction.Left  => (0, -1)
  case Direction.Right => (0, 1)

/** Every direction, in a stable order for exhaustive neighbor enumeration. */
val allDirections: Seq[Direction] = Direction.values.toSeq
