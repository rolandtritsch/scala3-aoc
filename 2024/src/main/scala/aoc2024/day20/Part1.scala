package aoc2024.day20

/** Minimum time saving, in picoseconds, that a counted cheat must achieve. */
private val minimumSaving = 100

/** The row and column offsets reachable by one cheat of at most two picoseconds. */
private val cheatOffsets: Seq[(Int, Int)] =
  for
    rowDelta <- -2 to 2
    colDelta <- -2 to 2
    steps = rowDelta.abs + colDelta.abs if steps >= 1 && steps <= 2
  yield (rowDelta, colDelta)

/** Count cheats lasting up to two picoseconds that save at least 100 picoseconds. */
def part1(racetrack: Racetrack): Int =
  val distances = trackDistances(racetrack, racetrack.start)
  distances.toSeq.map((position, distance) => cheatsFrom(distances, position, distance)).sum

/** Count qualifying cheats starting at `position`, whose start distance is `distance`. */
private def cheatsFrom(distances: Map[Position, Int], position: Position, distance: Int): Int =
  cheatOffsets.count { (rowDelta, colDelta) =>
    val target = Position(position.row + rowDelta, position.col + colDelta)
    val steps = rowDelta.abs + colDelta.abs
    distances.get(target)
      .exists(targetDistance => targetDistance - distance - steps >= minimumSaving)
  }
end cheatsFrom
