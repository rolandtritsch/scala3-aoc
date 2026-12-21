package aoc2021.day06

/** Days remaining until a single lanternfish spawns, from 0 through [[timerCount]] - 1. */
opaque type Timer = Int

/** The number of distinct internal timer values a lanternfish can carry (0 through 8). */
private[day06] val timerCount: Int = 9

private[day06] def timerValue(timer: Timer): Int = timer

/** Parse one comma-separated timer token, accepting only values `0` through `8`. */
private[day06] def parseTimer(text: String): Option[Timer] = text.toIntOption
  .filter(value => value >= 0 && value < timerCount)
