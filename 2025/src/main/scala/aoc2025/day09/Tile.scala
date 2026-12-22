package aoc2025.day09

/** One red tile at a grid coordinate. */
final case class Tile(x: Int, y: Int)

/** Inclusive tile area of the rectangle spanned by two opposite corners. */
def areaBetween(a: Tile, b: Tile): Long =
  (math.abs(a.x.toLong - b.x.toLong) + 1) * (math.abs(a.y.toLong - b.y.toLong) + 1)
