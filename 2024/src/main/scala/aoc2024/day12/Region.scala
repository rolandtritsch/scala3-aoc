package aoc2024.day12

import scala.annotation.tailrec

/** A connected group of garden plots growing the same plant type. */
final case class Region(plant: Char, positions: Seq[Position])

/** Number of plots in the region. */
def area(region: Region): Int = region.positions.size

/** Number of region sides not touching another plot of the same region. */
def perimeter(map: GardenMap, region: Region): Int = region.positions.map(position =>
  neighbors(position).count(neighbor => !plantAt(map, neighbor).contains(region.plant))
).sum

/** Every connected region of same-plant plots, touching orthogonally, in seed reading order. */
def regions(map: GardenMap): Seq[Region] = collectRegions(map, positions(map), Set.empty, Seq.empty)

/** Take the next unvisited plot as a region seed, flood-filling its whole region. */
@tailrec
private def collectRegions(
    map: GardenMap,
    remaining: Seq[Position],
    visited: Set[Position],
    collected: Seq[Region],
): Seq[Region] = remaining match
  case Seq()            => collected
  case position +: rest =>
    if visited.contains(position) then collectRegions(map, rest, visited, collected)
    else
      plantAt(map, position) match
        case Some(plant) =>
          val cells = floodFill(map, plant, Seq(position), Set(position))
          collectRegions(map, rest, visited ++ cells, collected :+ Region(plant, cells.toSeq))
        case None => collectRegions(map, rest, visited, collected)
end collectRegions

/** Expand a frontier of same-plant plots, collecting each reachable plot once. */
@tailrec
private def floodFill(
    map: GardenMap,
    plant: Char,
    frontier: Seq[Position],
    collected: Set[Position],
): Set[Position] = frontier match
  case Seq()            => collected
  case position +: rest =>
    val next = neighbors(position)
      .filter(neighbor => !collected.contains(neighbor) && plantAt(map, neighbor).contains(plant))
    floodFill(map, plant, rest ++ next, collected ++ next)
end floodFill
