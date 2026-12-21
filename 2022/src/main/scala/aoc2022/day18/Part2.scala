package aoc2022.day18

import scala.annotation.tailrec

private def boundsOf(occupied: Set[Cube]): Option[Bounds] =
  if occupied.isEmpty then None
  else
    val xs = occupied.map(_.x)
    val ys = occupied.map(_.y)
    val zs = occupied.map(_.z)
    Some(Bounds(xs.min - 1, xs.max + 1, ys.min - 1, ys.max + 1, zs.min - 1, zs.max + 1))
end boundsOf

private def inBounds(cube: Cube, bounds: Bounds): Boolean = cube.x >= bounds.minX &&
  cube.x <= bounds.maxX && cube.y >= bounds.minY && cube.y <= bounds.maxY &&
  cube.z >= bounds.minZ && cube.z <= bounds.maxZ

/** Flood-fill the air reachable from outside the droplet through face-adjacent cells. */
private def exteriorAir(occupied: Set[Cube]): Set[Cube] = boundsOf(occupied) match
  case None         => Set.empty
  case Some(bounds) =>
    val seed = Cube(bounds.minX, bounds.minY, bounds.minZ)

    @tailrec
    def loop(pending: Seq[Cube], visited: Set[Cube]): Set[Cube] = pending match
      case Nil          => visited
      case cube +: rest =>
        if visited.contains(cube) || occupied.contains(cube) then loop(rest, visited)
        else
          val next = neighbours(cube).filter(inBounds(_, bounds))
          loop(next ++ rest, visited + cube)
    end loop
    loop(Seq(seed), Set.empty)
end exteriorAir

/** Count the faces of the scanned droplet adjacent to air reachable from outside. */
def part2(input: Input): Long =
  val occupied = input.cubes.toSet
  val exterior = exteriorAir(occupied)
  input.cubes.flatMap(neighbours).count(cube => !occupied.contains(cube) && exterior.contains(cube))
    .toLong
