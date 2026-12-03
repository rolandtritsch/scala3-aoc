package aoc2018.day04

/** The number of times each guard is asleep on each minute of the midnight hour. */
def sleepMinutesByGuard(records: Seq[Record]): Map[Int, Vector[Int]] = records.sortBy(_.timestamp)
  .foldLeft(Observation(None, None, Map.empty))(applyRecord).asleepMinutes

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
