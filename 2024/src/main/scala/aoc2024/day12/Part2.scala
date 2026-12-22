package aoc2024.day12

/** Sum the area times number-of-sides price of fencing every region in the map. */
def part2(map: GardenMap): Long = regions(map)
  .map(region => area(region).toLong * sides(map, region)).sum

/** Number of straight fence sides bounding a region, one per fence corner. */
def sides(map: GardenMap, region: Region): Int =
  val cells = region.positions.toSet
  region.positions.map(position =>
    cornerDeltas.count((rowDelta, colDelta) => isCorner(cells, position, rowDelta, colDelta))
  ).sum

/** Diagonal offsets identifying each of a plot's four corners. */
private val cornerDeltas: Seq[(Int, Int)] = Seq((-1, -1), (-1, 1), (1, -1), (1, 1))

/** Whether the corner of `position` toward (`rowDelta`, `colDelta`) turns the fence. A corner turns
  * once when both orthogonal neighbors lie outside the region (convex), and once when both lie
  * inside but the diagonal neighbor does not (concave).
  */
private def isCorner(
    cells: Set[Position],
    position: Position,
    rowDelta: Int,
    colDelta: Int,
): Boolean =
  val rowNeighbor = cells.contains(Position(position.row + rowDelta, position.col))
  val colNeighbor = cells.contains(Position(position.row, position.col + colDelta))
  val diagonal = cells.contains(Position(position.row + rowDelta, position.col + colDelta))
  (!rowNeighbor && !colNeighbor) || (rowNeighbor && colNeighbor && !diagonal)
end isCorner
