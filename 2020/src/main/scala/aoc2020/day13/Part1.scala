package aoc2020.day13

/** Compute the earliest bus's ID multiplied by the minutes waited until it departs. */
def part1(input: Input): Long =
  val (bus, wait) = input.buses
    .map(scheduled => (scheduled.bus, waitFor(input.earliestDeparture, scheduled.bus)))
    .minBy { case (_, minutes) => minutes }
  bus.interval.toLong * wait

/** Minutes from the earliest departure until the next departure of this bus. */
private def waitFor(earliestDeparture: Long, bus: BusId): Long =
  val remainder = earliestDeparture % bus.interval.toLong
  if remainder == 0 then 0L else bus.interval.toLong - remainder
