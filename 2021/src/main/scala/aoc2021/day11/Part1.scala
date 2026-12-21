package aoc2021.day11

/** Simulate 100 energy steps and count the total number of flashes. */
def part1(input: Input): Int =
  val grid = input.grid
  val rows = grid.length
  val cols = grid.headOption.fold(0)(_.length)
  val initial = levelsOf(grid)
  (1 to 100).foldLeft((initial, 0)) { case ((levels, total), _) =>
    val (nextLevels, flashes) = simulateStep(levels, rows, cols)
    (nextLevels, total + flashes)
  }._2
end part1
