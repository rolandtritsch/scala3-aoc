package aoc2019.day01

/** Fuel required for the fuel itself: recursively compute total fuel. */
def totalFuelRequired(mass: Mass): Int =
  val fuel = fuelRequired(mass)
  if fuel <= 0 then 0
  else fuel + totalFuelRequired(Mass(fuel))

/** @return the sum of total fuel (module + its fuel's fuel) for all modules. */
def part2(input: Input): Int = input.masses.map(totalFuelRequired).sum
