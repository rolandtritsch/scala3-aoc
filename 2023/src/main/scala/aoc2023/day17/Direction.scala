package aoc2023.day17

/** A compass heading on the heat-loss map. */
enum Direction:
  case Up, Down, Left, Right
end Direction

/** The row and column change for one step in the given direction. */
def delta(direction: Direction): (Int, Int) = direction match
  case Direction.Up    => (-1, 0)
  case Direction.Down  => (1, 0)
  case Direction.Left  => (0, -1)
  case Direction.Right => (0, 1)

/** Every direction, in a stable order for exhaustive enumeration. */
val allDirections: Seq[Direction] = Direction.values.toSeq

/** The direction after a 90-degree turn to the left. */
def turnLeft(direction: Direction): Direction = direction match
  case Direction.Up    => Direction.Left
  case Direction.Left  => Direction.Down
  case Direction.Down  => Direction.Right
  case Direction.Right => Direction.Up

/** The direction after a 90-degree turn to the right. */
def turnRight(direction: Direction): Direction = direction match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Down
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Up
