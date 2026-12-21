package aoc2022.day19

/** Sum of each blueprint's quality level: its id times its best geodes in 24 minutes. */
def part1(input: Input): Int = input.blueprints
  .map(blueprint => blueprintIdValue(blueprint.id) * maxGeodes(blueprint, 24)).sum
