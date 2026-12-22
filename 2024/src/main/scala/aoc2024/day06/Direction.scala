package aoc2024.day06

/** The four directions the guard can face. */
enum Direction:
  case Up, Right, Down, Left
end Direction

/** Rotate a direction ninety degrees clockwise. */
def turnRight(direction: Direction): Direction = direction match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Down
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Up

/** The row and column offset of one step in `direction`. */
def delta(direction: Direction): (Int, Int) = direction match
  case Direction.Up    => (-1, 0)
  case Direction.Right => (0, 1)
  case Direction.Down  => (1, 0)
  case Direction.Left  => (0, -1)

/** The neighboring position one step ahead in `direction`. */
def step(position: Position, direction: Direction): Position =
  val (rowDelta, colDelta) = delta(direction)
  Position(position.row + rowDelta, position.col + colDelta)
