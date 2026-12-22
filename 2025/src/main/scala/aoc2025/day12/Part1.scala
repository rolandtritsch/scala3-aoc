package aoc2025.day12

/** How many of the farm's regions can hold every present they demand. */
def part1(farm: Farm): Int = farm.regions.count(fits)
