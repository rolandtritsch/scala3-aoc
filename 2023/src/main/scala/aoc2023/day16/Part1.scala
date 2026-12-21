package aoc2023.day16

/** Number of tiles energized by the beam entering the top-left corner heading right. */
def part1(contraption: Contraption): Int =
  energizedCount(contraption, Seq(Beam(Position(0, 0), Direction.Right)))
