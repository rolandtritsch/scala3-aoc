package aoc2019.day10

import scala.annotation.tailrec

/** Find the 200th asteroid vaporized from the best monitoring station.
  * Returns x*100 + y of that asteroid.
  */
def part2(map: AsteroidMap): Int =
  val station = findBestStation(map.asteroids)
  val targets = map.asteroids.filter(_ != station)

  // Group asteroids by their reduced direction vector; sort by distance within each group
  val byDirection: Map[(Int, Int), List[Position]] = targets
    .groupBy(t => reduce(t.x - station.x, t.y - station.y))
    .view
    .mapValues(_.sortBy(t => distSq(station, t)).toList)
    .toMap

  // Sort directions clockwise starting from up (negative y)
  val sortedDirections: Seq[(Int, Int)] = byDirection.keys.toSeq.sortBy(directionAngle)

  val twoHundredth = vaporize(sortedDirections.toList, sortedDirections.toList, byDirection, 1)
  twoHundredth.x * 100 + twoHundredth.y
end part2

/** Find the asteroid that can detect the most other asteroids. */
private def findBestStation(asteroids: Seq[Position]): Position =
  asteroids.maxBy(source => countVisible(source, asteroids))

/** Squared Euclidean distance between two positions. */
private def distSq(a: Position, b: Position): Int =
  val dx = a.x - b.x
  val dy = a.y - b.y
  dx * dx + dy * dy

/** Angle of a direction vector, measured clockwise from up (negative y), in [0, 2π). */
private def directionAngle(dir: (Int, Int)): Double =
  val (dx, dy) = dir
  val angle = math.atan2(dx.toDouble, -dy.toDouble)
  if angle < 0 then angle + 2 * math.Pi else angle

/** Vaporize asteroids one by one in clockwise order, returning the 200th. */
@tailrec
private def vaporize(
    dirs: List[(Int, Int)],
    allDirections: List[(Int, Int)],
    remaining: Map[(Int, Int), List[Position]],
    count: Int
): Position = dirs match
  case Nil => vaporize(allDirections, allDirections, remaining, count)
  case dir :: rest =>
    remaining.get(dir) match
      case Some(pos :: tail) =>
        if count == 200 then pos
        else vaporize(rest, allDirections, remaining.updated(dir, tail), count + 1)
      case _ => vaporize(rest, allDirections, remaining, count)
end vaporize
