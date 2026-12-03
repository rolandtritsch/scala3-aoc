package aoc2018.day20

/** The minimum shortest-path length, in doors, for a room to be counted in part 2. */
private val MinDoors = 1000

/** @return
  *   the number of rooms whose shortest path from the starting room passes through at least
  *   `MinDoors` doors.
  */
def part2(regex: Seq[Regex]): Int = distances(buildDoors(regex)).values.count(_ >= MinDoors)
