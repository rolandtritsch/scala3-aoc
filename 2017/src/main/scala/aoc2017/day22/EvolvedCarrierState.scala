package aoc2017.day22

/** The second part's full carrier-plus-grid state. */
final case class EvolvedCarrierState(
    nodes: Map[Position, NodeState],
    position: Position,
    direction: Direction,
)

end EvolvedCarrierState
