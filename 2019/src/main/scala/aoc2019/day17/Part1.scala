package aoc2019.day17

def part1(input: Input): Int =
  val (_, outputs) = runToCompletion(VMState.initial(input.program), Seq.empty)
  val grid = parseGrid(outputs)
  sumAlignmentParams(grid)

private def parseGrid(outputs: Seq[Long]): Vector[Vector[Char]] =
  outputs.map(_.toInt.toChar).mkString.split('\n').toVector.map(_.toVector)
end parseGrid

private def sumAlignmentParams(grid: Vector[Vector[Char]]): Int =
  val height = grid.length
  val width = grid.headOption.map(_.length).getOrElse(0)
  (for
    y <- 0 until height
    x <- 0 until width
    if grid(y)(x) == '#'
    if y > 0 && grid(y - 1)(x) == '#'
    if y < height - 1 && grid(y + 1)(x) == '#'
    if x > 0 && grid(y)(x - 1) == '#'
    if x < width - 1 && grid(y)(x + 1) == '#'
  yield x * y).sum
end sumAlignmentParams
