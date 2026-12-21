package aoc2021.day07

/** The position whose fuel cost is minimal for linear movement: a median of the swarm.
  *
  * Every step costs one fuel, so total fuel as a function of the target position is convex and
  * minimized at any median. For an even count, the two middle positions and every position between
  * them are equally optimal; the upper-middle one is returned here.
  */
private def medianPosition(swarm: Swarm): Option[Position] =
  val sorted = swarm.positions.sortBy(positionValue)
  sorted.lift(sorted.length / 2)

/** Align every crab on a median position, spending one fuel per horizontal step. */
def part1(input: Input): Long =
  // An empty swarm is rejected while parsing, so it only guards the lookup; it burns no fuel.
  medianPosition(input.swarm).fold(0L)(target => linearFuelTo(input.swarm, target))
