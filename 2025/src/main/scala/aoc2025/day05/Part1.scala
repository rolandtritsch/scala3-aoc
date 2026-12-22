package aoc2025.day05

/** Count available ingredient IDs that fall within at least one fresh range. */
def part1(database: Database): Long = database.available
  .count(id => database.ranges.exists(range => contains(range, id))).toLong
