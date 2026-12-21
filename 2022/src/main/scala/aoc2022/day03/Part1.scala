package aoc2022.day03

/** Sum the priorities of the one item type shared by each rucksack's compartments. */
def part1(input: Input): Int = input.rucksacks
  .map(rucksack => sharedItems(rucksack).map(priority).sum).sum
