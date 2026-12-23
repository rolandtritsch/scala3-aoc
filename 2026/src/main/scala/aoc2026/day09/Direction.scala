package aoc2026.day09

/** One of the four grid directions a trace can connect in. */
enum Direction:
  case Up, Down, Left, Right
end Direction

/** The opposite direction, used to check that two adjacent traces agree. */
def opposite(direction: Direction): Direction = direction match
  case Direction.Up    => Direction.Down
  case Direction.Down  => Direction.Up
  case Direction.Left  => Direction.Right
  case Direction.Right => Direction.Left

/** Row and column offset of one step in the given direction. */
def offset(direction: Direction): (Int, Int) = direction match
  case Direction.Up    => (-1, 0)
  case Direction.Down  => (1, 0)
  case Direction.Left  => (0, -1)
  case Direction.Right => (0, 1)
