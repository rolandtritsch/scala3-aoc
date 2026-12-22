package aoc2023.day21

import scala.collection.mutable

/** Number of steps the Elf needs in part 2. */
private val part2Steps: Long = 26501365L

/** Plots reachable in exactly 26,501,365 steps on the endlessly repeating garden. */
def part2(garden: Garden): Long =
  val offset = borderDistance(garden)
  val period = garden.rows
  val distances = shortestDistances(garden, offset + 2 * period)
  val counts = (0 to 2).map(k => reachableFromDistances(distances, offset + k * period))
  interpolate(counts, (part2Steps - offset) / period)
end part2

/** Plots reachable in exactly the given steps when the map repeats in all directions. */
def reachableCountInfinite(garden: Garden, steps: Int): Long =
  reachableFromDistances(shortestDistances(garden, steps), steps)

/** Shortest distances from the start to every plot within the given step bound. */
private def shortestDistances(garden: Garden, maxSteps: Int): Map[Position, Int] =
  val distances = mutable.HashMap.empty[Position, Int]
  val queue = mutable.Queue.empty[Position]
  distances.update(garden.start, 0)
  queue.enqueue(garden.start)
  visit(garden, maxSteps, distances, queue)
  distances.toMap
end shortestDistances

/** Drain the breadth-first queue, recording each plot's shortest distance. */
@annotation.tailrec
private def visit(
    garden: Garden,
    maxSteps: Int,
    distances: mutable.HashMap[Position, Int],
    queue: mutable.Queue[Position],
): Unit =
  if queue.isEmpty then ()
  else
    val current = queue.dequeue()
    val distance = distances(current)
    if distance >= maxSteps then ()
    else
      for next <- orthogonal(current) do
        if distances.contains(next) || !isPeriodicPlot(garden, next) then ()
        else
          distances.update(next, distance + 1)
          queue.enqueue(next)
    visit(garden, maxSteps, distances, queue)
end visit

/** The four positions one orthogonal step away from the position. */
private def orthogonal(position: Position): Seq[Position] = Seq(
  Position(position.row - 1, position.column),
  Position(position.row + 1, position.column),
  Position(position.row, position.column - 1),
  Position(position.row, position.column + 1),
)
end orthogonal

/** True when the position is a plot in the infinitely tiled garden. */
private def isPeriodicPlot(garden: Garden, position: Position): Boolean = tileAt(
  garden,
  Position(Math.floorMod(position.row, garden.rows), Math.floorMod(position.column, garden.columns)),
).contains(Tile.Plot)

/** Count plots reachable in exactly the given steps from shortest-path distances. */
private def reachableFromDistances(distances: Map[Position, Int], steps: Int): Long = distances
  .valuesIterator.count(distance => distance <= steps && (steps - distance) % 2 == 0).toLong

/** Distance from the start to the nearest edge of the garden map. */
private def borderDistance(garden: Garden): Int = Seq(
  garden.start.row,
  garden.start.column,
  garden.rows - 1 - garden.start.row,
  garden.columns - 1 - garden.start.column,
).min
end borderDistance

/** Evaluate the quadratic through three evenly spaced sample counts. */
private def interpolate(counts: Seq[Long], k: Long): Long =
  val firstDifference = counts(1) - counts(0)
  val secondDifference = counts(2) - 2 * counts(1) + counts(0)
  counts(0) + k * firstDifference + (k * (k - 1) / 2) * secondDifference
