package aoc2018.day11

/** The fuel-cell grid spans coordinates `1` through `300` on each axis. */
private val GridSize = 300

/** A selected square of fuel cells measures `3` by `3`. */
private val SquareSize = 3

/** @return the top-left coordinate of the `3x3` square with the largest total power. */
def part1(serial: SerialNumber): Coordinate =
  val grid = buildGrid(serialValue(serial))
  topLeftCoordinates.maxBy(coord => windowSum(grid, coord.x, coord.y))

private def topLeftCoordinates: Seq[Coordinate] =
  for
    y <- 1 to (GridSize - SquareSize + 1)
    x <- 1 to (GridSize - SquareSize + 1)
  yield Coordinate(x, y)

private def buildGrid(serial: Int): Array[Int] = Array.tabulate(GridSize * GridSize) { offset =>
  val x = offset % GridSize + 1
  val y = offset / GridSize + 1
  powerLevel(x, y, serial)
}

private def windowSum(grid: Array[Int], x: Int, y: Int): Int = (for
  dy <- 0 until SquareSize
  dx <- 0 until SquareSize
yield grid(index(x + dx, y + dy))).sum

private def index(x: Int, y: Int): Int = (y - 1) * GridSize + (x - 1)
