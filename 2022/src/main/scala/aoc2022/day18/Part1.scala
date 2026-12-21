package aoc2022.day18

/** Count the faces of the scanned droplet not touching another cube. */
def part1(input: Input): Long =
  val occupied = input.cubes.toSet
  input.cubes.map(cube => exposedFaces(cube, occupied).toLong).sum
