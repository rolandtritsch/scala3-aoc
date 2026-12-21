package aoc2021.day11

/** Find the first step during which every octopus flashes at the same time. */
def part2(input: Input): Option[Int] =
  val rows = input.grid.length
  val cols = input.grid.headOption.fold(0)(_.length)
  firstAllFlashStep(levelsOf(input.grid), rows, cols)

/** Lazily simulate steps until a step produces a flash from every octopus.
  *
  * The lazy stream lets the search stop at the first all-flash step without simulating further.
  */
private def firstAllFlashStep(levels: Vector[Int], rows: Int, cols: Int): Option[Int] =
  val total = rows * cols
  LazyList.unfold((levels, 1)) { case (current, step) =>
    val (next, flashes) = simulateStep(current, rows, cols)
    Some(((step, flashes == total), (next, step + 1)))
  }.collectFirst { case (step, true) => step }
end firstAllFlashStep
