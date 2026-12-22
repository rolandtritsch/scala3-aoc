package aoc2024.day10

/** Sum the number of distinct height-9 hiking trails starting at each trailhead. */
def part2(map: TopographicMap): Int = positions(map)
  .withFilter(position => heightAt(map, position).contains(0))
  .map(position => trailCount(map, position)).sum

/** Number of distinct ascending trails from `position` to any height-9 position. */
private def trailCount(map: TopographicMap, position: Position): Int = heightAt(map, position) match
  case Some(9)      => 1
  case Some(height) => uphillNeighbors(map, position, height).map(next => trailCount(map, next)).sum
  case None         => 0

/** In-bounds neighbors one height higher than `height`. */
private def uphillNeighbors(map: TopographicMap, position: Position, height: Int): Seq[Position] =
  Seq((-1, 0), (1, 0), (0, -1), (0, 1))
    .map((rowDelta, colDelta) => Position(position.row + rowDelta, position.col + colDelta))
    .filter(candidate => heightAt(map, candidate).contains(height + 1))
