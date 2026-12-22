package aoc2024.day18

/** Number of bytes that fall before searching for a path in part 1. */
private val fallLimit = 1024

/** Shortest path length from the top-left to the bottom-right after 1024 bytes fall. */
def part1(space: MemorySpace): Option[Int] = shortestPath(space, fallLimit)
