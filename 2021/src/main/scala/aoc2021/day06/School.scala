package aoc2021.day06

/** A validated population of lanternfish, indexed by each fish's internal timer value.
  *
  * `counts(timer)` is how many fish currently carry that timer. Aggregating fish by timer keeps
  * each simulated day independent of the (potentially huge) number of individual fish.
  */
final case class School(counts: IndexedSeq[Long])
end School

/** The total number of lanternfish in the school. */
private[day06] def schoolSize(school: School): Long = school.counts.sum

/** Count how many fish of the school carry each timer value. */
private[day06] def schoolFromTimers(timers: Seq[Timer]): School =
  val counts = timers.foldLeft(IndexedSeq.fill(timerCount)(0L)) { (accumulated, timer) =>
    val value = timerValue(timer)
    accumulated.updated(value, accumulated(value) + 1L)
  }
  School(counts)
end schoolFromTimers

/** Advance the school by one day.
  *
  * Every fish whose timer is 0 resets to 6 and spawns a new fish with timer 8; every other fish's
  * timer decreases by 1. So timer 6 receives the old timer-7 fish plus the spawning fish, timer 8
  * holds exactly the spawning fish, and each lower timer receives the fish that had one more day
  * left.
  */
private[day06] def advanceDay(school: School): School =
  val counts = school.counts
  val spawning = counts(0)
  // Every fish loses one day; the spawning fish reappear with timer 8.
  val shifted = counts.drop(1) :+ spawning
  // The spawning fish also restart their own cycle at timer 6.
  School(shifted.updated(6, shifted(6) + spawning))
end advanceDay

/** Simulate `days` days of lanternfish growth, returning the resulting school. */
private[day06] def simulate(school: School, days: Int): School = (1 to days)
  .foldLeft(school)((current, _) => advanceDay(current))
