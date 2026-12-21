package aoc2021.day13

/** Count visible dots after completing only the first fold instruction. */
def part1(input: Input): Int = input.folds.headOption
  .fold(input.dots.size)(fold => foldDots(input.dots, fold).size)
