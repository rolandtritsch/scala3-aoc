package aoc2017.day11

def part1(input: Input): Int =
  val finalPos = input.steps
    .foldLeft(CubeCoord.origin)((pos, dir) => pos + CubeCoord.fromDirection(dir))
  finalPos.distance
