package aoc2024.day08

/** Count unique in-bounds antinodes created by pairs of antennas sharing a frequency. */
def part1(map: AntennaMap): Int = map.antennas.groupBy(_.frequency).values
  .flatMap(antinodesForGroup(map, _)).toSet.size

/** Collect every antinode formed by each unordered pair of antennas in one frequency group. */
private def antinodesForGroup(map: AntennaMap, antennas: Seq[Antenna]): Seq[Position] =
  for
    (first, index) <- antennas.zipWithIndex
    second <- antennas.drop(index + 1)
    position <- antinodes(map, first.position, second.position)
  yield position
end antinodesForGroup

/** The two in-bounds antinodes mirrored across a pair of antenna positions. */
private def antinodes(map: AntennaMap, first: Position, second: Position): Seq[Position] =
  val rowDelta = second.row - first.row
  val colDelta = second.col - first.col
  Seq(
    Position(first.row - rowDelta, first.col - colDelta),
    Position(second.row + rowDelta, second.col + colDelta),
  ).filter(inBounds(map, _))
end antinodes
