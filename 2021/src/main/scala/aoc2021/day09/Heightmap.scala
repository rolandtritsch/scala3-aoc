package aoc2021.day09

/** A row-major heightmap; every row has the same positive width. */
final case class Heightmap(rows: Seq[Seq[Height]])
end Heightmap

/** Look up a location's height, returning None when it falls outside the map. */
private[day09] def heightAt(map: Heightmap, position: Position): Option[Height] = map.rows
  .lift(position.row).flatMap(_.lift(position.col))

private val neighbourOffsets: Seq[(Int, Int)] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))

/** Every orthogonal neighbour of a position that falls inside the map. */
private[day09] def neighbours(map: Heightmap, position: Position): Seq[Position] = neighbourOffsets
  .map((dr, dc) => Position(position.row + dr, position.col + dc))
  .filter(heightAt(map, _).isDefined)

/** Find every location lower than all of its in-bounds orthogonal neighbours. */
private[day09] def lowPoints(map: Heightmap): Seq[Position] =
  for
    (row, r) <- map.rows.zipWithIndex
    (h, c) <- row.zipWithIndex
    position = Position(r, c) if isLowPoint(map, position, h)
  yield position
end lowPoints

private def isLowPoint(map: Heightmap, position: Position, h: Height): Boolean = neighbourOffsets
  .forall { (dr, dc) =>
    val neighbour = Position(position.row + dr, position.col + dc)
    heightAt(map, neighbour).forall(n => heightValue(n) > heightValue(h))
  }
