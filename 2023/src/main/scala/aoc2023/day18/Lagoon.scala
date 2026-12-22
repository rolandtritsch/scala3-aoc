package aoc2023.day18

/** The lagoon outline's corners in digging order, starting at and returning to the origin. */
def outline(digs: Seq[Dig]): Seq[Point] = digs
  .scanLeft(Point(0L, 0L))((point, dig) => advance(point, dig.direction, dig.distance))

/** Twice the area enclosed by the polygon through the given corners, using the shoelace formula. */
def twiceArea(corners: Seq[Point]): Long = corners.zip(corners.drop(1))
  .map((from, to) => from.x * to.y - to.x * from.y).sum

/** Metres of trench dug, which is also the number of lattice points on the lagoon boundary. */
def boundaryPoints(digs: Seq[Dig]): Long = digs.map(_.distance).sum

/** Cubic metres of lava the lagoon holds once the trench and its interior are one metre deep.
  *
  * Every excavated metre is one lattice point. Pick's theorem gives the number of lattice points
  * inside or on the boundary as `area + boundary / 2 + 1`, so the volume follows from the shoelace
  * area and the dug trench length alone.
  */
def lagoonVolume(digs: Seq[Dig]): Long =
  val doubleArea = math.abs(twiceArea(outline(digs)))
  val boundary = boundaryPoints(digs)
  (doubleArea + boundary) / 2 + 1
