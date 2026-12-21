package aoc2022.day03

/** Sum the priorities of the one badge item type shared by each three-Elf group. */
def part2(input: Input): Int = input.groups.map(group => sharedAmongGroup(group).map(priority).sum)
  .sum
