package aoc2021.day09

import scala.annotation.tailrec

import aoc2021.util.AocError

/** Every non-9 location in the map; basins are the connected components of these. */
private def openPositions(map: Heightmap): Set[Position] = (for
  (row, r) <- map.rows.zipWithIndex
  (h, c) <- row.zipWithIndex if heightValue(h) < 9
yield Position(r, c)).toSet

/** Orthogonal neighbours of a position that are inside the map and not height 9. */
private def openNeighbours(map: Heightmap, position: Position): Seq[Position] =
  neighbours(map, position).filter(p => heightAt(map, p).exists(h => heightValue(h) < 9))

/** Collect the connected component of non-9 locations reachable from the frontier. */
@tailrec
private def flood(map: Heightmap, frontier: Seq[Position], visited: Set[Position]): Set[Position] =
  frontier match
    case Seq()           => visited
    case current +: rest =>
      val next = openNeighbours(map, current).filterNot(visited.contains)
      flood(map, rest ++ next, visited ++ next)
end flood

/** Sizes of all basins, found as connected components of locations below height 9. */
private def basinSizes(map: Heightmap): Seq[Int] =
  @tailrec
  def loop(remaining: Set[Position], sizes: Seq[Int]): Seq[Int] = remaining.headOption match
    case None        => sizes
    case Some(start) =>
      val component = flood(map, Seq(start), Set(start))
      loop(remaining -- component, sizes :+ component.size)
  loop(openPositions(map), Seq.empty)
end basinSizes

/** Product of the sizes of the three largest basins, or an error if fewer than three exist. */
def part2(input: Input): Either[AocError, Long] =
  val largest = basinSizes(input.heightmap).sorted.reverse
  if largest.length < 3 then
    Left(
      AocError
        .ValidationError(s"Day09 part2: expected at least three basins, found ${largest.length}")
    )
  else Right(largest.take(3).map(_.toLong).product)
end part2
