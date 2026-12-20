package aoc2020.day12

/** Compute the Manhattan distance from the start after applying Part One's rules. */
def part1(input: Input): Int =
  val end = input.actions.foldLeft(State(Position(0, 0), Facing.East))(step)
  manhattanDistance(end.position)

private def step(state: State, action: Action): State = action match
  case Action.North(units)       => state.copy(position = moved(state.position, 0, units))
  case Action.South(units)       => state.copy(position = moved(state.position, 0, -units))
  case Action.East(units)        => state.copy(position = moved(state.position, units, 0))
  case Action.West(units)        => state.copy(position = moved(state.position, -units, 0))
  case Action.TurnLeft(degrees)  => state.copy(facing = rotateLeft(state.facing, degrees))
  case Action.TurnRight(degrees) => state.copy(facing = rotateRight(state.facing, degrees))
  case Action.Forward(units)     =>
    val delta = facingDelta(state.facing, units)
    state.copy(position = moved(state.position, delta._1, delta._2))
end step

private def facingDelta(facing: Facing, units: Int): (Int, Int) = facing match
  case Facing.North => (0, units)
  case Facing.East  => (units, 0)
  case Facing.South => (0, -units)
  case Facing.West  => (-units, 0)
