package aoc2025.day01

/** Count every click that leaves the dial pointing at 0, mid-rotation or at the end. */
def part2(rotations: Seq[Rotation]): Long = rotations
  .foldLeft((50, 0L)) { case ((position, hits), rotation) =>
    (rotate(position, rotation), hits + zeroHits(position, rotation))
  }._2

/** Clicks in one rotation whose resulting position is 0, including the final position. */
private def zeroHits(position: Int, rotation: Rotation): Long = rotation.direction match
  case Direction.Right => Math.floorDiv(position + rotation.distance, 100).toLong
  case Direction.Left  =>
    (Math.floorDiv(position - 1, 100) - Math.floorDiv(position - rotation.distance - 1, 100)).toLong
