package aoc2024.day20

/** The row and column offsets reachable by one cheat of at most 20 picoseconds. */
private val cheatOffsets20: Seq[(Int, Int, Int)] =
  for
    rowDelta <- -20 to 20
    colDelta <- -20 to 20
    steps = rowDelta.abs + colDelta.abs if steps >= 1 && steps <= 20
  yield (rowDelta, colDelta, steps)

/** Count cheats lasting up to 20 picoseconds that save at least 100 picoseconds. */
def part2(racetrack: Racetrack): Int =
  val distances = trackDistances(racetrack, racetrack.start)
  distances.toSeq.map((position, distance) => cheatsFrom20(distances, position, distance)).sum

/** Count qualifying cheats starting at `position`, whose start distance is `distance`. */
private def cheatsFrom20(distances: Map[Position, Int], position: Position, distance: Int): Int =
  cheatOffsets20.count { (rowDelta, colDelta, steps) =>
    val target = Position(position.row + rowDelta, position.col + colDelta)
    distances.get(target)
      .exists(targetDistance => targetDistance - distance - steps >= minimumSaving)
  }
end cheatsFrom20
