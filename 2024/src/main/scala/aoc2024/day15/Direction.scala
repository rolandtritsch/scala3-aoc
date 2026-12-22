package aoc2024.day15

/** The four orthogonal directions the robot can attempt to move. */
enum Direction:
  case Up, Down, Left, Right
end Direction

/** The row and column change for one step in `direction`. */
def delta(direction: Direction): (Int, Int) = direction match
  case Direction.Up    => (-1, 0)
  case Direction.Down  => (1, 0)
  case Direction.Left  => (0, -1)
  case Direction.Right => (0, 1)

/** The position one step from `position` in `direction`. */
def advance(position: Position, direction: Direction): Position =
  val (rowDelta, colDelta) = delta(direction)
  Position(position.row + rowDelta, position.col + colDelta)
