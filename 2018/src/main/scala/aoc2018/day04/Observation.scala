package aoc2018.day04

/** Sleep bookkeeping accumulated while scanning records in chronological order. */
final case class Observation(
    guardId: Option[Int],
    sleepStart: Option[Int],
    asleepMinutes: Map[Int, Vector[Int]],
)
