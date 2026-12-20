package aoc2020.day12

/** Compute the Manhattan distance from the start after applying Part Two's rules. */
def part2(input: Input): Int =
  val start = WaypointState(Position(0, 0), Position(10, 1))
  val end = input.actions.foldLeft(start)(stepWaypoint)
  manhattanDistance(end.ship)

private def stepWaypoint(state: WaypointState, action: Action): WaypointState = action match
  case Action.North(units)       => state.copy(waypoint = moved(state.waypoint, 0, units))
  case Action.South(units)       => state.copy(waypoint = moved(state.waypoint, 0, -units))
  case Action.East(units)        => state.copy(waypoint = moved(state.waypoint, units, 0))
  case Action.West(units)        => state.copy(waypoint = moved(state.waypoint, -units, 0))
  case Action.TurnLeft(degrees)  => state.copy(waypoint = rotate(state.waypoint, -(degrees / 90)))
  case Action.TurnRight(degrees) => state.copy(waypoint = rotate(state.waypoint, degrees / 90))
  case Action.Forward(units)     =>
    val distance = moved(state.ship, state.waypoint.east * units, state.waypoint.north * units)
    state.copy(ship = distance)
end stepWaypoint

/** Rotate a waypoint offset clockwise around the ship by a count of quarter turns. */
private def rotate(position: Position, quarterTurns: Int): Position =
  val turns = Math.floorMod(quarterTurns, 4)
  (0 until turns).foldLeft(position)((p, _) => Position(p.north, -p.east))
