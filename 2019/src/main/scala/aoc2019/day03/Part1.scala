package aoc2019.day03

/** A point on the grid. */
private type Point = (Int, Int)

/** Generate all points a wire visits (including the path between moves), starting from the origin
  * (0,0), but excluding the origin itself.
  */
private def traceWire(moves: Seq[Move]): Set[Point] = moves.foldLeft((Set.empty[Point], (0, 0))):
  case ((visited, (x, y)), Move(dir, dist)) =>
    val segment: Seq[Point] = dir match
      case Direction.U => (1 to dist).map(n => (x, y + n))
      case Direction.D => (1 to dist).map(n => (x, y - n))
      case Direction.R => (1 to dist).map(n => (x + n, y))
      case Direction.L => (1 to dist).map(n => (x - n, y))
    val newVisited = visited ++ segment
    val newPos = segment.last
    (newVisited, newPos)
._1
end traceWire

/** Manhattan distance from origin. */
private def manhattan(p: Point): Int = p._1.abs + p._2.abs

/** Find the Manhattan distance to the closest intersection (excluding origin). */
def part1(input: Input): Int =
  val wireAPoints = traceWire(input.wireA.moves)
  val wireBPoints = traceWire(input.wireB.moves)
  val intersections = wireAPoints.intersect(wireBPoints)
  intersections.map(manhattan).min
