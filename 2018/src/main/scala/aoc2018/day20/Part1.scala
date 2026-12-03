package aoc2018.day20

/** @return the largest number of doors on a shortest path from the starting room to any room. */
def part1(regex: Seq[Regex]): Int = distances(buildDoors(regex)).values.max
