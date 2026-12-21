package aoc2023.day10

enum Direction:
  case North, South, East, West
end Direction

/** The direction opposite to the given one. */
def opposite(direction: Direction): Direction = direction match
  case Direction.North => Direction.South
  case Direction.South => Direction.North
  case Direction.East  => Direction.West
  case Direction.West  => Direction.East

/** The row and column change for one step in the given direction. */
def delta(direction: Direction): (Int, Int) = direction match
  case Direction.North => (-1, 0)
  case Direction.South => (1, 0)
  case Direction.East  => (0, 1)
  case Direction.West  => (0, -1)
