package aoc2018.day18

/** The total resource value after ten minutes: wooded acres multiplied by lumberyard acres. */
def part1(area: Area): Int =
  val after = (1 to 10).foldLeft(area)((acc, _) => next(acc))
  after.count(Cell.Trees) * after.count(Cell.Lumberyard)
