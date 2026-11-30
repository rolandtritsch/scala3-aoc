package aoc2017.day11

def part2(input: Input): Int = input.steps
  .scanLeft(CubeCoord.origin)((pos, dir) => pos + CubeCoord.fromDirection(dir)).map(_.distance).max
