package aoc2020.day17

private val neighborOffsets: Seq[(Int, Int, Int)] =
  for
    dx <- -1 to 1
    dy <- -1 to 1
    dz <- -1 to 1 if dx != 0 || dy != 0 || dz != 0
  yield (dx, dy, dz)

private def neighbors(cube: Cube): Seq[Cube] = neighborOffsets
  .map((dx, dy, dz) => Cube(cube.x + dx, cube.y + dy, cube.z + dz))

private def activeNeighborCount(active: Set[Cube], cube: Cube): Int = neighbors(cube)
  .count(active.contains)

private def nextActive(active: Set[Cube]): Set[Cube] =
  val candidates = active ++ active.flatMap(neighbors)
  candidates.filter { cube =>
    val count = activeNeighborCount(active, cube)
    if active.contains(cube) then count == 2 || count == 3 else count == 3
  }
end nextActive

/** Count cubes active after six 3-dimensional boot cycles. */
def part1(input: Input): Int =
  val initial = input.initial.map(cell => Cube(cell.x, cell.y, 0))
  (0 until 6).foldLeft(initial)((active, _) => nextActive(active)).size
