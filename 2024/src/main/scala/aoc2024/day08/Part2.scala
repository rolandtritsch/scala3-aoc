package aoc2024.day08

/** Count unique in-bounds positions lying on a line through two antennas of the same frequency. */
def part2(map: AntennaMap): Int = map.antennas.groupBy(_.frequency).values
  .flatMap(resonantAntinodesForGroup(map, _)).toSet.size

/** Every in-bounds position on the line through each unordered pair in one frequency group. */
private def resonantAntinodesForGroup(map: AntennaMap, antennas: Seq[Antenna]): Seq[Position] =
  for
    (first, index) <- antennas.zipWithIndex
    second <- antennas.drop(index + 1)
    position <- linePositions(map, first.position, second.position)
  yield position
end resonantAntinodesForGroup

/** Every in-bounds grid position on the infinite line through two distinct antenna positions. */
private def linePositions(map: AntennaMap, first: Position, second: Position): Seq[Position] =
  val rowDelta = second.row - first.row
  val colDelta = second.col - first.col
  // Distinct antenna cells guarantee a non-zero delta, so the divisor is positive and the
  // reduced step visits every integer grid position on the line, including gaps between antennas.
  val divisor = gcd(math.abs(rowDelta), math.abs(colDelta))
  val stepRow = rowDelta / divisor
  val stepCol = colDelta / divisor
  walkLine(map, first, stepRow, stepCol) ++ walkLine(map, first, -stepRow, -stepCol)
end linePositions

/** Walk from a start along one step direction while positions stay in bounds, including start. */
private def walkLine(map: AntennaMap, start: Position, stepRow: Int, stepCol: Int): Seq[Position] =
  // Each step moves at least one coordinate by one cell, so the longest in-bounds run cannot
  // exceed the map's larger dimension; both coordinates move monotonically, so leaving the
  // bounds ends the run for good.
  val limit = math.max(map.rows, map.cols)
  (0 to limit).map(k => Position(start.row + k * stepRow, start.col + k * stepCol))
    .takeWhile(position => inBounds(map, position))
end walkLine

/** Greatest common divisor of two non-negative integers. */
@scala.annotation.tailrec
private def gcd(a: Int, b: Int): Int = if b == 0 then a else gcd(b, a % b)
