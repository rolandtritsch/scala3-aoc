package aoc2018.day05

/** @return the length of the shortest polymer after removing one unit type and fully reacting. */
def part2(input: Input): Int = input.units.map(_.kind).distinct
  .map(kind => fullyReact(input.units.filterNot(_.kind == kind)).size).min
