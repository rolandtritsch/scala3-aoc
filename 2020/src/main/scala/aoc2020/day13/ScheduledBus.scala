package aoc2020.day13

/** An in-service bus paired with the offset at which it must depart from a candidate timestamp. */
final case class ScheduledBus(bus: BusId, offset: Int)
