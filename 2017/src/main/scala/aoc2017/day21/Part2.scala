package aoc2017.day21

/** The number of enhancement iterations the second part runs. */
val part2Iterations: Int = 18

/** How many pixels are on after running the enhancement eighteen times. */
def part2(book: RuleBook): Int = onCountAfter(book, startGrid, part2Iterations)
