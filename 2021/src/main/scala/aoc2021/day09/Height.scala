package aoc2021.day09

/** A cave location's height, constrained to 0..9. */
opaque type Height = Int

private[day09] def height(value: Int): Option[Height] = Option.when(value >= 0 && value <= 9)(value)

private[day09] def heightValue(h: Height): Int = h

/** Parse a single digit character into a Height. */
private[day09] def parseHeight(char: Char): Option[Height] =
  if char >= '0' && char <= '9' then height(char - '0') else None
