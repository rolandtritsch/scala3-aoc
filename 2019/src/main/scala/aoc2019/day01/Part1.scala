package aoc2019.day01

/** Fuel required for a module: floor(mass / 3) - 2. */
def fuelRequired(mass: Mass): Int = mass.value / 3 - 2

/** @return the sum of fuel required for all modules. */
def part1(input: Input): Int = input.masses.map(fuelRequired).sum
