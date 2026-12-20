package aoc2020.day16

/** Sum every nearby-ticket value that no field accepts. */
def part1(input: Input): Int = input.nearbyTickets.flatMap(_.values)
  .filterNot(value => isValidForAnyField(input.fields, value)).sum
