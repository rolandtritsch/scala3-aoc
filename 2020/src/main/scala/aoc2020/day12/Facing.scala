package aoc2020.day12

/** Compass direction, ordered clockwise so a right turn advances one ordinal. */
enum Facing:
  case North, East, South, West
end Facing

/** Rotate clockwise by a validated multiple of 90 degrees. */
def rotateRight(facing: Facing, degrees: Int): Facing =
  val quarterTurns = (degrees / 90) % 4
  Facing.fromOrdinal((facing.ordinal + quarterTurns) % 4)

/** Rotate counter-clockwise by a validated multiple of 90 degrees. */
def rotateLeft(facing: Facing, degrees: Int): Facing =
  val quarterTurns = (degrees / 90) % 4
  Facing.fromOrdinal((facing.ordinal - quarterTurns + 4) % 4)
