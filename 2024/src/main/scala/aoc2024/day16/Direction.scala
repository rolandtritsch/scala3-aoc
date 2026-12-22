package aoc2024.day16

/** The four orthogonal directions the reindeer can face. */
enum Direction:
  case North, East, South, West
end Direction

/** The direction 90 degrees clockwise from `direction`. */
def turnClockwise(direction: Direction): Direction = direction match
  case Direction.North => Direction.East
  case Direction.East  => Direction.South
  case Direction.South => Direction.West
  case Direction.West  => Direction.North

/** The direction 90 degrees counterclockwise from `direction`. */
def turnCounterClockwise(direction: Direction): Direction = direction match
  case Direction.North => Direction.West
  case Direction.West  => Direction.South
  case Direction.South => Direction.East
  case Direction.East  => Direction.North

/** The position one tile from `position` in `direction`. */
def step(position: Position, direction: Direction): Position = direction match
  case Direction.North => Position(position.row - 1, position.col)
  case Direction.East  => Position(position.row, position.col + 1)
  case Direction.South => Position(position.row + 1, position.col)
  case Direction.West  => Position(position.row, position.col - 1)
