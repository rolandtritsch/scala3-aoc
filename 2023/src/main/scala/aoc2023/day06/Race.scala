package aoc2023.day06

/** One boat race: the total time allowed and the record distance to beat. */
final case class Race(time: Long, distance: Long)

/** Number of whole-millisecond hold times that travel farther than the record. */
def waysToBeat(race: Race): Long = (0L to race.time)
  .count(hold => hold * (race.time - hold) > race.distance).toLong
