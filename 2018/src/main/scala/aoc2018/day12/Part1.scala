package aoc2018.day12

/** Sum of the numbered pots that contain a plant after twenty generations of spread.
  *
  * Each generation grows or empties every pot within two steps of the current leftmost and
  * rightmost plants. A pot grows a plant exactly when its five-pot window is a spread pattern; any
  * other window leaves the pot empty.
  */
def part1(garden: Garden): Int =
  val patterns = spreadPatterns(garden)
  val start = positions(garden.initial)
  val after = (1 to 20).foldLeft(start)((plants, _) => nextGeneration(plants, patterns))
  after.sum
