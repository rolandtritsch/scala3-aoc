package aoc2021.day11

/** The energy level of one octopus.
  *
  * Initial levels are 0..9; cascade increments may temporarily exceed 9 before flashing.
  */
opaque type Energy = Int

private[day11] def energy(value: Int): Energy = value

private[day11] def energyValue(level: Energy): Int = level

private[day11] def parseEnergy(symbol: Char): Option[Energy] = Option
  .when(symbol >= '0' && symbol <= '9')(energy(symbol - '0'))
