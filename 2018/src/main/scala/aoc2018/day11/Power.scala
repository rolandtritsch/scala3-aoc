package aoc2018.day11

/** Power level of the fuel cell at `x, y` in a grid with the given serial number. */
private[day11] def powerLevel(x: Int, y: Int, serial: Int): Int =
  val rackId = x + 10
  val hundreds = (rackId * y + serial) * rackId / 100 % 10
  hundreds - 5
