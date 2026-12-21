package aoc2020.day24

/** Count of tiles left black after flipping every path's destination tile once per occurrence. */
def part1(input: Input): Int = initialBlackTiles(input.paths).size
