package aoc2022.day01

/** Most calories carried by any single Elf. */
def part1(input: Input): Int = input.elves
  .foldLeft(0)((best, elf) => math.max(best, totalCalories(elf)))
