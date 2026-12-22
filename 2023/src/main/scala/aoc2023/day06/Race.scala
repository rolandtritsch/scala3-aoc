package aoc2023.day06

import scala.annotation.tailrec

/** One boat race: the total time allowed and the record distance to beat. */
final case class Race(time: Long, distance: Long)

/** Number of whole-millisecond hold times that travel farther than the record. */
def waysToBeat(race: Race): Long =
  val half = race.time / 2
  if distanceAt(race.time, half) <= BigInt(race.distance) then 0L
  else race.time - 2 * firstWinningHold(race.time, race.distance, 0L, half) + 1

/** Distance travelled when the button is held for `hold` of `time` milliseconds. */
private def distanceAt(time: Long, hold: Long): BigInt = BigInt(hold) * BigInt(time - hold)

/** Smallest winning hold in [low, high], given `high` wins and travel rises up to `high`. */
@tailrec
private def firstWinningHold(time: Long, distance: Long, low: Long, high: Long): Long =
  if low >= high then low
  else
    val mid = low + (high - low) / 2
    if distanceAt(time, mid) > BigInt(distance) then firstWinningHold(time, distance, low, mid)
    else firstWinningHold(time, distance, mid + 1, high)
end firstWinningHold
