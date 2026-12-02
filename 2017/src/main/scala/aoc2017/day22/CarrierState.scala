package aoc2017.day22

/** The full state of the virus carrier and the grid after a burst. */
final case class CarrierState(infected: Set[Position], position: Position, direction: Direction)

end CarrierState
