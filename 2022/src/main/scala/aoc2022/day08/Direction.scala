package aoc2022.day08

/** The four orthogonal directions a tree can be viewed from. */
enum Direction:
  case Up, Down, Left, Right
end Direction

/** The position one step from `position` in `direction`. */
def step(position: Position, direction: Direction): Position = direction match
  case Direction.Up    => Position(position.row - 1, position.column)
  case Direction.Down  => Position(position.row + 1, position.column)
  case Direction.Left  => Position(position.row, position.column - 1)
  case Direction.Right => Position(position.row, position.column + 1)
