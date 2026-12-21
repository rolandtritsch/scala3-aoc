package aoc2021.day07

/** Total fuel burned to move every crab onto `target` when step k costs k fuel.
  *
  * Moving n steps costs 1 + 2 + ... + n = n * (n + 1) / 2.
  */
private def quadraticFuelTo(swarm: Swarm, target: Position): Long = swarm.positions.map(pos =>
  val steps = distanceBetween(pos, target).toLong
  steps * (steps + 1) / 2
).sum

/** Every integer position between the swarm's extremes, any of which could be optimal. */
private def candidatePositions(swarm: Swarm): Seq[Position] =
  val values = swarm.positions.map(positionValue)
  values.minOption.zip(values.maxOption).toSeq.flatMap { case (low, high) =>
    (low to high).map(position)
  }

/** Align every crab on the position minimizing the increasing per-step fuel cost. */
def part2(input: Input): Long = candidatePositions(input.swarm)
  .map(target => quadraticFuelTo(input.swarm, target)).minOption.getOrElse(0L)
