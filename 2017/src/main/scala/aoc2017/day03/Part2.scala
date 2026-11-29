package aoc2017.day03

def part2(input: Input): Int =
  val target = input.value

  @scala.annotation.tailrec
  def loop(
      grid: Map[(Int, Int), Int],
      x: Int,
      y: Int,
      direction: Int,
      stepsInDir: Int,
      stepsTaken: Int,
      turnCount: Int,
  ): Int =
    // Move one step in current direction
    val (nx, ny) = direction match
      case 0 => (x + 1, y) // right
      case 1 => (x, y + 1) // up
      case 2 => (x - 1, y) // left
      case 3 => (x, y - 1) // down

    // Calculate value as sum of 8 neighbors
    val value = (for
      dx <- -1 to 1
      dy <- -1 to 1 if dx != 0 || dy != 0
      v <- grid.get((nx + dx, ny + dy))
    yield v).sum

    val ngrid = grid.updated((nx, ny), value)

    if value > target then value
    else
      val nStepsTaken = stepsTaken + 1
      if nStepsTaken == stepsInDir then
        val ndir = (direction + 1) % 4
        val nturnCount = turnCount + 1
        val nStepsInDir = if nturnCount % 2 == 0 then stepsInDir + 1 else stepsInDir
        loop(ngrid, nx, ny, ndir, nStepsInDir, 0, nturnCount)
      else loop(ngrid, nx, ny, direction, stepsInDir, nStepsTaken, turnCount)

  end loop

  loop(Map((0, 0) -> 1), 0, 0, 0, 1, 0, 0)

end part2
