package aoc2018.day04

/** @return
  *   the guard id times the minute that guard is asleep most often, choosing the guard with the
  *   most total sleep.
  */
def part1(input: Input): Int =
  val asleep = sleepMinutesByGuard(input.records)
  val (guardId, minutes) = asleep.maxBy { case (_, counts) => counts.sum }
  guardId * minutes.zipWithIndex.maxBy { case (count, _) => count }._2

private def sleepMinutesByGuard(records: Seq[Record]): Map[Int, Vector[Int]] = records
  .sortBy(_.timestamp).foldLeft(Observation(None, None, Map.empty))(applyRecord).asleepMinutes

private def applyRecord(observation: Observation, record: Record): Observation = record.event match
  case Event.BeginShift(guardId) => observation.copy(guardId = Some(guardId), sleepStart = None)
  case Event.FallAsleep          => observation.copy(sleepStart = Some(record.timestamp.minute))
  case Event.WakeUp              => markAsleep(observation, record.timestamp.minute)

private def markAsleep(observation: Observation, wakeMinute: Int): Observation =
  (observation.guardId, observation.sleepStart) match
    case (Some(guardId), Some(fallMinute)) =>
      val minutes = observation.asleepMinutes.getOrElse(guardId, Vector.fill(60)(0))
      val updated = (fallMinute until wakeMinute)
        .foldLeft(minutes)((acc, minute) => acc.updated(minute, acc(minute) + 1))
      observation.copy(
        sleepStart = None,
        asleepMinutes = observation.asleepMinutes.updated(guardId, updated),
      )
    case _ => observation
end markAsleep
