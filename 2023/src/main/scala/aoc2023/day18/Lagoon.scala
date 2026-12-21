package aoc2023.day18

/** The lagoon outline's corners in digging order, starting at and returning to the origin. */
def outline(steps: Seq[Step]): Seq[Point] = steps
  .scanLeft(Point(0L, 0L))((point, step) => advance(point, step.direction, step.distance))

/** Twice the area enclosed by the polygon through the given corners, using the shoelace formula. */
def twiceArea(corners: Seq[Point]): Long = corners.zip(corners.drop(1))
  .map((from, to) => from.x * to.y - to.x * from.y).sum

/** Metres of trench dug, which is also the number of lattice points on the lagoon boundary. */
def boundaryPoints(steps: Seq[Step]): Long = steps.map(_.distance).sum

/** Cubic metres of lava the lagoon holds once the trench and its interior are one metre deep.
  *
  * Every excavated metre is one lattice point. Pick's theorem gives the number of lattice points
  * inside or on the boundary as `area + boundary / 2 + 1`, so the volume follows from the shoelace
  * area and the dug trench length alone.
  */
def lagoonVolume(steps: Seq[Step]): Long =
  val doubleArea = math.abs(twiceArea(outline(steps)))
  val boundary = boundaryPoints(steps)
  (doubleArea + boundary) / 2 + 1
