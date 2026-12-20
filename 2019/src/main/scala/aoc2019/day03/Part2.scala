package aoc2019.day03

/** Generate all points a wire visits with their cumulative step count, starting from the origin
  * (0,0), but excluding the origin itself. Each point is mapped to the fewest steps to reach it.
  */
private def traceWireWithSteps(moves: Seq[Move]): Map[Point, Int] = moves
  .foldLeft((Map.empty[Point, Int], (0, 0), 0)):
    case ((visited, (x, y), steps), Move(dir, dist)) =>
      val segment: Seq[(Point, Int)] = dir match
        case Direction.U => (1 to dist).map(n => ((x, y + n), steps + n))
        case Direction.D => (1 to dist).map(n => ((x, y - n), steps + n))
        case Direction.R => (1 to dist).map(n => ((x + n, y), steps + n))
        case Direction.L => (1 to dist).map(n => ((x - n, y), steps + n))
      val newVisited = segment.toMap ++ visited // keep earliest step count for each point
      val newPos = segment.last._1
      val newSteps = segment.last._2
      (newVisited, newPos, newSteps)
  ._1
end traceWireWithSteps

/** Find the fewest combined steps to reach an intersection (excluding origin). */
def part2(input: Input): Int =
  val wireASteps = traceWireWithSteps(input.wireA.moves)
  val wireBSteps = traceWireWithSteps(input.wireB.moves)
  val intersectionPoints = wireASteps.keySet.intersect(wireBSteps.keySet)
  intersectionPoints.map(p => wireASteps(p) + wireBSteps(p)).min
