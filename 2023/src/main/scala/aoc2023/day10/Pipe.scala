package aoc2023.day10

enum Pipe:
  case Vertical
  case Horizontal
  case NorthEast
  case NorthWest
  case SouthWest
  case SouthEast
  case Ground
  case Start
end Pipe

/** Directions a shaped pipe connects to; Ground and Start have no known connections. */
def connections(pipe: Pipe): Set[Direction] = pipe match
  case Pipe.Vertical   => Set(Direction.North, Direction.South)
  case Pipe.Horizontal => Set(Direction.East, Direction.West)
  case Pipe.NorthEast  => Set(Direction.North, Direction.East)
  case Pipe.NorthWest  => Set(Direction.North, Direction.West)
  case Pipe.SouthWest  => Set(Direction.South, Direction.West)
  case Pipe.SouthEast  => Set(Direction.South, Direction.East)
  case Pipe.Ground     => Set.empty
  case Pipe.Start      => Set.empty
end connections

/** True when the pipe connects in the given direction. */
def connects(pipe: Pipe, direction: Direction): Boolean = connections(pipe).contains(direction)
