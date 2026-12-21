package aoc2022.day24

import scala.annotation.tailrec

/** Blizzard cells for every minute of one wrap-around period.
  *
  * `occupied(minute % period)` holds the interior cells a blizzard occupies at that minute; the
  * configuration repeats exactly after `period` minutes.
  */
private[day24] final case class BlizzardMasks(period: Int, occupied: Vector[Set[Position]])
end BlizzardMasks

/** Precompute the blizzard cells for one full period so lookups are O(1). */
private[day24] def blizzardMasks(valley: Valley): BlizzardMasks =
  val period = wrapPeriod(valley)
  BlizzardMasks(period, Vector.tabulate(period)(minute => occupiedAt(valley, minute)))

/** Interior cells holding at least one blizzard at the given minute. */
private def occupiedAt(valley: Valley, minute: Int): Set[Position] = valley.blizzards
  .map(blizzard => positionAt(valley, blizzard, minute)).toSet

/** Where one blizzard is at the given minute, wrapping around the interior. */
private def positionAt(valley: Valley, blizzard: Blizzard, minute: Int): Position =
  val rowCount = interiorRowCount(valley)
  val columnCount = interiorColumnCount(valley)
  val row = blizzard.start.row
  val column = blizzard.start.column
  blizzard.direction match
    case Direction.Right => Position(row, 1 + wrap(column - 1 + minute, columnCount))
    case Direction.Left  => Position(row, 1 + wrap(column - 1 - minute, columnCount))
    case Direction.Down  => Position(1 + wrap(row - 1 + minute, rowCount), column)
    case Direction.Up    => Position(1 + wrap(row - 1 - minute, rowCount), column)
end positionAt

/** Least non-negative remainder of `value` modulo `modulus`. */
private def wrap(value: Int, modulus: Int): Int = ((value % modulus) + modulus) % modulus

/** Minutes after which every blizzard returns to its starting cell. */
private def wrapPeriod(valley: Valley): Int =
  val rowCount = interiorRowCount(valley)
  val columnCount = interiorColumnCount(valley)
  rowCount / greatestCommonDivisor(rowCount, columnCount) * columnCount

@tailrec
private def greatestCommonDivisor(a: Int, b: Int): Int =
  if b == 0 then a else greatestCommonDivisor(b, a % b)
