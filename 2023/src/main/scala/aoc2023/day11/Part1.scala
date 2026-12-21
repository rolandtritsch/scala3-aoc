package aoc2023.day11

/** Sum of shortest-path lengths between every pair of galaxies once cosmic expansion doubles each
  * empty row and column.
  */
def part1(universe: Universe): Long = shortestPathSum(universe, factor = 2L)
