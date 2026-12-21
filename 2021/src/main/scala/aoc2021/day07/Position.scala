package aoc2021.day07

/** A crab submarine's horizontal position, a non-negative distance from the origin. */
opaque type Position = Int

private[day07] def position(value: Int): Position = value

private[day07] def positionValue(pos: Position): Int = pos

/** The horizontal distance, in single-step moves, between two positions. */
private[day07] def distanceBetween(left: Position, right: Position): Int = math
  .abs(positionValue(left) - positionValue(right))

/** Parse one comma-separated position token, accepting only non-negative integers. */
private[day07] def parsePosition(text: String): Option[Position] = text.trim.toIntOption
  .withFilter(_ >= 0).map(position)
