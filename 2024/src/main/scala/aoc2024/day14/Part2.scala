package aoc2024.day14

/** Fewest seconds until the robots cluster into the Christmas tree picture in the official space.
  */
def part2(robots: Robots): Long = pictureSecond(robots, DefaultSpace)

/** Second of the tightest cluster within one full configuration period in `space`.
  *
  * The Christmas tree picture packs the robots into touching tiles, whereas every other frame
  * scatters them, so the picture frame is the one with the most orthogonally adjacent robot pairs.
  * Each robot's motion repeats after `lcm(width, height)` seconds, so scanning a single period
  * visits every distinct frame exactly once; ties keep the earliest second.
  */
def pictureSecond(robots: Robots, space: Space): Long =
  val (bestSeconds, _) = (0L until periodOf(space))
    .foldLeft((0L, -1L)) { case (best @ (_, bestScore), seconds) =>
      val score = adjacentPairs(robots, space, seconds)
      if score > bestScore then (seconds, score) else best
    }
  bestSeconds
end pictureSecond

/** Count pairs of robots standing on orthogonally adjacent tiles `seconds` after the start. */
def adjacentPairs(robots: Robots, space: Space, seconds: Long): Long =
  // A Set makes each neighbour lookup O(1); a Seq would make a frame quadratic in robot count.
  val occupied = robots.values.map(robot => positionAfter(robot, space, seconds)).toSet
  occupied.foldLeft(0L) { (count, position) =>
    val rightAdjacent = position.x + 1 < space.width &&
      occupied.contains(Position(position.x + 1, position.y))
    val belowAdjacent = position.y + 1 < space.height &&
      occupied.contains(Position(position.x, position.y + 1))
    count + (if rightAdjacent then 1L else 0L) + (if belowAdjacent then 1L else 0L)
  }
end adjacentPairs

/** Seconds until every robot's motion repeats: the least common multiple of both wrap sizes. */
def periodOf(space: Space): Long =
  val common = greatestCommonDivisor(space.width, space.height)
  space.width / common * space.height

/** Greatest common divisor of two positive wrap sizes, by Euclid's algorithm. */
@scala.annotation.tailrec
private def greatestCommonDivisor(a: Long, b: Long): Long =
  if b == 0 then a else greatestCommonDivisor(b, a % b)
