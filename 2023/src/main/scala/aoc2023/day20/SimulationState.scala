package aoc2023.day20

/** The complete state of the network after some number of button presses. */
final case class SimulationState(
    flipFlops: Map[String, Boolean],
    conjunctionHigh: Map[String, Set[String]],
    lowCount: Long,
    highCount: Long,
)
