package aoc2020.day17

private val neighborOffsets4d: Seq[(Int, Int, Int, Int)] =
  for
    dx <- -1 to 1
    dy <- -1 to 1
    dz <- -1 to 1
    dw <- -1 to 1 if dx != 0 || dy != 0 || dz != 0 || dw != 0
  yield (dx, dy, dz, dw)

private def neighbors4(cube: HyperCube): Seq[HyperCube] = neighborOffsets4d
  .map((dx, dy, dz, dw) => HyperCube(cube.x + dx, cube.y + dy, cube.z + dz, cube.w + dw))

private def activeNeighborCount4(active: Set[HyperCube], cube: HyperCube): Int = neighbors4(cube)
  .count(active.contains)

private def nextActive4(active: Set[HyperCube]): Set[HyperCube] =
  val candidates = active ++ active.flatMap(neighbors4)
  candidates.filter { cube =>
    val count = activeNeighborCount4(active, cube)
    if active.contains(cube) then count == 2 || count == 3 else count == 3
  }
end nextActive4

/** Count cubes active after six 4-dimensional boot cycles. */
def part2(input: Input): Int =
  val initial = input.initial.map(cell => HyperCube(cell.x, cell.y, 0, 0))
  (0 until 6).foldLeft(initial)((active, _) => nextActive4(active)).size
