package aoc2024.day14

/** Seconds that part 1 waits before measuring the safety factor. */
val Part1Seconds: Long = 100

/** Multiply the robot counts in the four quadrants after 100 seconds in the official space. */
def part1(robots: Robots): Long = safetyFactor(robots, DefaultSpace, Part1Seconds)

/** Multiply the robot counts in the four quadrants after `seconds` in `space`. */
def safetyFactor(robots: Robots, space: Space, seconds: Long): Long =
  val midX = space.width / 2
  val midY = space.height / 2
  val (topLeft, topRight, bottomLeft, bottomRight) = robots.values
    .foldLeft((0L, 0L, 0L, 0L)) { case ((tl, tr, bl, br), robot) =>
      val position = positionAfter(robot, space, seconds)
      if position.x < midX && position.y < midY then (tl + 1, tr, bl, br)
      else if position.x > midX && position.y < midY then (tl, tr + 1, bl, br)
      else if position.x < midX && position.y > midY then (tl, tr, bl + 1, br)
      else if position.x > midX && position.y > midY then (tl, tr, bl, br + 1)
      else (tl, tr, bl, br)
    }
  topLeft * topRight * bottomLeft * bottomRight
end safetyFactor
