package aoc2023.day14

import scala.annotation.tailrec

/** Number of spin cycles part 2 runs before measuring the load. */
private val totalCycles: Long = 1000000000L

/** Total load on the north support beams after one billion spin cycles. */
def part2(platform: Platform): Int = load(spinCycles(platform, Map.empty, 0L))

/** Tilt the platform west: every row rolls toward the west edge. */
def tiltWest(platform: Platform): Platform = Platform(platform.rows.map(tiltColumn))

/** Tilt the platform east: every row rolls toward the east edge. */
def tiltEast(platform: Platform): Platform =
  Platform(platform.rows.map(row => tiltColumn(row.reverse).reverse))

/** Tilt the platform south: every column rolls toward the south edge. */
def tiltSouth(platform: Platform): Platform =
  Platform(transposed(platform).rows.map(column => tiltColumn(column.reverse).reverse).transpose)

/** One spin cycle: north, then west, then south, then east. */
def spinCycle(platform: Platform): Platform = tiltEast(tiltSouth(tiltWest(tiltNorth(platform))))

/** Spin the platform `totalCycles` times, skipping ahead once the layout repeats.
  *
  * `seen` maps every layout already spun to the cycle count that produced it, so the first repeated
  * layout reveals the cycle's start and period; the remaining spins then reduce modulo that period
  * instead of running the full billion cycles.
  */
@tailrec
private def spinCycles(state: Platform, seen: Map[Platform, Long], cycles: Long): Platform =
  if cycles == totalCycles then state
  else
    seen.get(state) match
      case Some(repeatStart) =>
        val period = cycles - repeatStart
        val remaining = (totalCycles - cycles) % period
        spinRemaining(state, remaining)
      case None => spinCycles(spinCycle(state), seen.updated(state, cycles), cycles + 1)
end spinCycles

/** Spin the already-repeating layout the leftover number of times. */
@tailrec
private def spinRemaining(state: Platform, remaining: Long): Platform =
  if remaining == 0 then state else spinRemaining(spinCycle(state), remaining - 1)
