package aoc2022.day11

/** Simulation state for the no-relief variant: item queues and inspection counts. */
private final case class State2(
    items: Map[MonkeyId, Seq[BigInt]],
    inspections: Map[MonkeyId, BigInt],
)
end State2
