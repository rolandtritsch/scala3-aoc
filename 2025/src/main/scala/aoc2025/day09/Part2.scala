package aoc2025.day09

import aoc2025.util.AocError

/** Largest rectangle with red corners whose every tile is red or green.
  *
  * The green tiles are the lattice points on the closed loop through the red tiles in input order
  * and all lattice points inside that loop.
  */
def part2(floor: Floor): Either[AocError, Long] =
  val points = floor.tiles.toVector
  if points.length < 2 then Left(AocError.ValidationError("expected at least two red tiles"))
  else if !closesOrthogonally(points) then
    Left(AocError.ValidationError("expected adjacent red tiles to share a row or column"))
  else largestAllowedArea(points)
end part2

/** Check that every consecutive pair of tiles, including the wrap-around pair, shares a row or
  * column.
  */
private def closesOrthogonally(points: Vector[Tile]): Boolean = points.indices.forall { index =>
  val current = points(index)
  val next = points((index + 1) % points.length)
  current.x == next.x || current.y == next.y
}

/** Largest allowed rectangle area, or a validation error when the loop has no room for one. */
private def largestAllowedArea(points: Vector[Tile]): Either[AocError, Long] =
  val compressed = compress(points)
  val columnIndex = compressed.columns.zipWithIndex.toMap
  val rowIndex = compressed.rows.zipWithIndex.toMap
  val best = (0 until points.length).foldLeft(0L) { (bestArea, first) =>
    ((first + 1) until points.length).foldLeft(bestArea) { (innerBest, second) =>
      val a = points(first)
      val b = points(second)
      val blocked = blockedCount(
        compressed.blockedPrefix,
        rowIndex(a.y),
        rowIndex(b.y),
        columnIndex(a.x),
        columnIndex(b.x),
      )
      if blocked == 0 then innerBest.max(areaBetween(a, b)) else innerBest
    }
  }
  Right(best)
end largestAllowedArea

/** Compress the lattice points into representative lines that behave identically for the loop.
  *
  * Each distinct vertex coordinate is its own representative, and every strict gap between
  * consecutive vertex coordinates adds one representative; no loop edge can start or end strictly
  * inside such a gap.
  */
private def compress(points: Vector[Tile]): CompressedFloor =
  val columns = representativeCoordinates(points.map(_.x).distinct.sorted)
  val rows = representativeCoordinates(points.map(_.y).distinct.sorted)
  val (vertical, horizontal) = loopEdges(points)
  val blockedPrefix = Array.ofDim[Int](rows.length + 1, columns.length + 1)
  for rowIndex <- rows.indices do
    val allowed = allowedRow(rows(rowIndex), columns, vertical, horizontal)
    for columnIndex <- columns.indices do
      val blocked = if allowed(columnIndex) then 0 else 1
      blockedPrefix(rowIndex + 1)(columnIndex + 1) = blocked +
        blockedPrefix(rowIndex)(columnIndex + 1) + blockedPrefix(rowIndex + 1)(columnIndex) -
        blockedPrefix(rowIndex)(columnIndex)
  CompressedFloor(columns, rows, blockedPrefix)
end compress

/** One sorted representative for every single vertex coordinate and every strict gap between two
  * consecutive vertex coordinates.
  */
private def representativeCoordinates(values: Vector[Int]): Vector[Int] = values.zipWithIndex
  .flatMap { (value, index) =>
    val gap = values.lift(index + 1).withFilter(_ > value + 1).map(_ => value + 1).toSeq
    value +: gap
  }

/** Split the closed loop into vertical and horizontal edges. */
private def loopEdges(points: Vector[Tile]): (Vector[VerticalEdge], Vector[HorizontalEdge]) = points
  .indices.foldLeft((Vector.empty[VerticalEdge], Vector.empty[HorizontalEdge])) { (acc, index) =>
    val current = points(index)
    val next = points((index + 1) % points.length)
    if current.x == next.x then
      val edge = VerticalEdge(current.x, math.min(current.y, next.y), math.max(current.y, next.y))
      (acc._1 :+ edge, acc._2)
    else
      val edge = HorizontalEdge(current.y, math.min(current.x, next.x), math.max(current.x, next.x))
      (acc._1, acc._2 :+ edge)
  }
end loopEdges

/** Whether each compressed column at `y` is red or green. */
private def allowedRow(
    y: Int,
    columns: Vector[Int],
    vertical: Vector[VerticalEdge],
    horizontal: Vector[HorizontalEdge],
): Vector[Boolean] =
  val crossings = vertical.withFilter(edge => edge.yLow <= y && y < edge.yHigh).map(_.x).sorted
  val verticalBoundary = vertical.withFilter(edge => edge.yLow <= y && y <= edge.yHigh).map(_.x)
    .toSet
  val horizontalBoundary = horizontal.filter(_.y == y)
  columns.map { x =>
    val inside = crossings.count(_ > x) % 2 == 1
    val onVertical = verticalBoundary.contains(x)
    val onHorizontal = horizontalBoundary.exists(edge => edge.xLow <= x && x <= edge.xHigh)
    inside || onVertical || onHorizontal
  }
end allowedRow

/** Number of compressed grid representatives outside the loop inside the inclusive rectangle. */
private def blockedCount(
    prefix: Array[Array[Int]],
    rowA: Int,
    rowB: Int,
    columnA: Int,
    columnB: Int,
): Int =
  val rowLow = math.min(rowA, rowB)
  val rowHigh = math.max(rowA, rowB)
  val columnLow = math.min(columnA, columnB)
  val columnHigh = math.max(columnA, columnB)
  prefix(rowHigh + 1)(columnHigh + 1) - prefix(rowLow)(columnHigh + 1) -
    prefix(rowHigh + 1)(columnLow) + prefix(rowLow)(columnLow)
end blockedCount
