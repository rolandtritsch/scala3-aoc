package aoc2024.day12

/** Sum the area times perimeter price of fencing every region in the map. */
def part1(map: GardenMap): Long = regions(map)
  .map(region => area(region).toLong * perimeter(map, region)).sum
