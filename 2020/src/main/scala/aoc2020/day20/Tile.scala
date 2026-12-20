package aoc2020.day20

/** A square monochrome tile: its unique ID and rows of '#'/'.' cells. */
final case class Tile(id: TileId, rows: Seq[String])

/** The tile's four border sides: top, bottom, left, then right. */
private[day20] def tileEdges(tile: Tile): Seq[Edge] =
  val top = edge(tile.rows.head)
  val bottom = edge(tile.rows.last)
  val left = edge(tile.rows.map(_.head).mkString)
  val right = edge(tile.rows.map(_.last).mkString)
  Seq(top, bottom, left, right)
end tileEdges
