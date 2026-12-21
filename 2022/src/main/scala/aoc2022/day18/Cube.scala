package aoc2022.day18

/** One 1x1x1 cube of the scanned lava droplet. */
final case class Cube(x: Int, y: Int, z: Int)
end Cube

private val offsets: Seq[(Int, Int, Int)] =
  Seq((1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0), (0, 0, 1), (0, 0, -1))

/** The six cubes sharing a face with this cube. */
def neighbours(cube: Cube): Seq[Cube] = offsets
  .map((dx, dy, dz) => Cube(cube.x + dx, cube.y + dy, cube.z + dz))

/** Count this cube's faces not touching an occupied neighbour. */
def exposedFaces(cube: Cube, occupied: Set[Cube]): Int = neighbours(cube)
  .count(neighbour => !occupied.contains(neighbour))
