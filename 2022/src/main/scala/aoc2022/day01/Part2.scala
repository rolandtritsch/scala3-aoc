package aoc2022.day01

/** Total calories carried by the three Elves with the most Calories. */
def part2(input: Input): Int = input.elves.map(totalCalories).sorted(using Ordering.Int.reverse)
  .take(3).sum
