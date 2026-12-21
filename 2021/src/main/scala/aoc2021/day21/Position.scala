package aoc2021.day21

/** A board space numbered 1 through 10 on the circular track. */
opaque type Position = Int

/** The number of spaces on the circular track. */
private[day21] val positionCount: Int = 10

private[day21] def position(value: Int): Position = value

private[day21] def positionValue(pos: Position): Int = pos

/** Advance a pawn forward around the track, wrapping from 10 back to 1. */
private[day21] def movePosition(pos: Position, steps: Int): Position =
  position(((positionValue(pos) - 1 + steps) % positionCount) + 1)

/** Parse a board space, accepting only the integers 1 through 10. */
private[day21] def parsePosition(text: String): Option[Position] = text.trim.toIntOption
  .withFilter(value => value >= 1 && value <= positionCount).map(position)
