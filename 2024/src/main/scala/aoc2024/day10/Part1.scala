package aoc2024.day10

import scala.annotation.tailrec

/** Sum the number of distinct height-9 positions reachable from each trailhead. */
def part1(map: TopographicMap): Int = positions(map)
  .withFilter(position => heightAt(map, position).contains(0))
  .map(position => reachableNines(map, position).size).sum

/** Breadth-first search for every height-9 position reachable by climbing one step at a time. */
private def reachableNines(map: TopographicMap, start: Position): Set[Position] =
  explore(map, Seq(start), Set(start), Set.empty)

/** Expand a frontier of trail positions, collecting each height-9 position reached. */
@tailrec
private def explore(
    map: TopographicMap,
    frontier: Seq[Position],
    visited: Set[Position],
    nines: Set[Position],
): Set[Position] = frontier match
  case Seq()            => nines
  case position +: rest =>
    val next = heightAt(map, position).toSeq.flatMap { height =>
      neighbors(position).filter(candidate =>
        !visited.contains(candidate) && heightAt(map, candidate).contains(height + 1)
      )
    }
    val nextNines = if heightAt(map, position).contains(9) then nines + position else nines
    explore(map, rest ++ next, visited ++ next, nextNines)
end explore

/** The up, down, left, and right grid neighbors of a position. */
private def neighbors(position: Position): Seq[Position] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
  .map((rowDelta, colDelta) => Position(position.row + rowDelta, position.col + colDelta))
