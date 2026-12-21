package aoc2021.day07

/** The validated crab submarines, each at its horizontal position. */
final case class Swarm(positions: Seq[Position])
end Swarm

/** Total fuel burned to move every crab onto `target` at one fuel per step. */
private[day07] def linearFuelTo(swarm: Swarm, target: Position): Long = swarm.positions
  .map(pos => distanceBetween(pos, target).toLong).sum
