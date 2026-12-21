package aoc2023.day18

enum Direction:
  case Up, Down, Left, Right
end Direction

/** The coordinate change for one metre dug in the given direction. */
def delta(direction: Direction): (Long, Long) = direction match
  case Direction.Up    => (0L, -1L)
  case Direction.Down  => (0L, 1L)
  case Direction.Left  => (-1L, 0L)
  case Direction.Right => (1L, 0L)
