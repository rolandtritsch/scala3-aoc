package aoc2018.day11

/** The fuel-cell grid spans coordinates `1` through `300` on each axis. */
private val GridSize = 300

/** @return the fuel-cell square of any size with the largest total power. */
def part2(serial: SerialNumber): Square =
  val sums = summedArea(serialValue(serial))
  (1 to GridSize).map(size => bestSquareForSize(sums, size))
    .maxBy(square => squareTotal(sums, square))

private def bestSquareForSize(sums: Array[Int], size: Int): Square =
  val squares =
    for
      y <- 1 to (GridSize - size + 1)
      x <- 1 to (GridSize - size + 1)
    yield Square(x, y, size)
  squares.maxBy(square => squareTotal(sums, square))
end bestSquareForSize

private def summedArea(serial: Int): Array[Int] =
  val side = GridSize + 1
  val table = Array.fill(side * side)(0)
  for
    y <- 1 to GridSize
    x <- 1 to GridSize
  do
    table(index(side, x, y)) = powerLevel(x, y, serial) + table(index(side, x - 1, y)) +
      table(index(side, x, y - 1)) - table(index(side, x - 1, y - 1))
  table
end summedArea

private def index(side: Int, x: Int, y: Int): Int = y * side + x

private def squareTotal(sums: Array[Int], square: Square): Int =
  val side = GridSize + 1
  val right = square.x + square.size - 1
  val bottom = square.y + square.size - 1
  sums(index(side, right, bottom)) - sums(index(side, square.x - 1, bottom)) -
    sums(index(side, right, square.y - 1)) + sums(index(side, square.x - 1, square.y - 1))
end squareTotal
