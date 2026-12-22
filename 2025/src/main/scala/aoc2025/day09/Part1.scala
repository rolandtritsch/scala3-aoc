package aoc2025.day09

/** Largest rectangle area between any two red tiles taken as opposite corners. */
def part1(floor: Floor): Long = largestArea(floor.tiles)

/** Largest area of a rectangle with two tiles at opposite corners, counting every tile inside.
  *
  * Area is inclusive of both corner coordinates: `(|dx| + 1) * (|dy| + 1)`.
  */
def largestArea(tiles: Seq[Tile]): Long =
  val points = tiles.toVector
  (0 until points.length).foldLeft(0L) { (best, i) =>
    ((i + 1) until points.length)
      .foldLeft(best)((innerBest, j) => innerBest.max(areaBetween(points(i), points(j))))
  }
end largestArea

/** Inclusive tile area of the rectangle spanned by two opposite corners. */
private def areaBetween(a: Tile, b: Tile): Long =
  (math.abs(a.x.toLong - b.x.toLong) + 1) * (math.abs(a.y.toLong - b.y.toLong) + 1)
