package aoc2018.day17

/** @return the number of tiles reachable by water between the scan's lowest and highest clay. */
def part1(input: Input): Int =
  val grid = simulate(input)
  grid.reachedCount(input.minY, input.maxY)
