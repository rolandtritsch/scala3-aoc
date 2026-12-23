package aoc2026.day02

/** Starting at red, follow the program and report the total distance traveled. */
def part1(program: Seq[WaypointColor]): Long = program
  .foldLeft(State(WaypointColor.Red, 0L)) { (state, target) =>
    State(target, state.distance + distanceToNext(state.color, target))
  }.distance
