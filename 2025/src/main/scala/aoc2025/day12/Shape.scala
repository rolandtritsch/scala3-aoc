package aoc2025.day12

/** One standard present shape: its puzzle index and the cells its diagram marks with `#`.
  *
  * The cells are normalized so that the shape's bounding box starts at (0, 0).
  */
final case class Shape(id: Int, cells: Seq[Cell])

/** Number of grid cells the shape covers. */
def shapeArea(shape: Shape): Int = shape.cells.length

/** The distinct footprints the shape takes under rotation and flipping.
  *
  * Presents may be rotated and flipped, so packing tries every orientation. Each footprint is
  * normalized to (0, 0) and ordered row by row, so identical orientations compare equal and only
  * appear once.
  */
def orientations(shape: Shape): Seq[Seq[Cell]] =
  val quarters: Seq[Seq[Cell]] = (0 until 4).scanLeft(shape.cells)((cells, _) => rotate(cells))
  (quarters ++ quarters.map(flip)).map(normalized).distinct

/** Shift a footprint so its bounding box starts at (0, 0), with cells in row-major order. */
def normalized(cells: Seq[Cell]): Seq[Cell] =
  val minX = cells.map(_.x).minOption.getOrElse(0)
  val minY = cells.map(_.y).minOption.getOrElse(0)
  cells.map(cell => Cell(cell.x - minX, cell.y - minY)).sortBy(cell => (cell.y, cell.x))

/** Rotate a footprint a quarter turn; the intermediate negative offsets are normalized away. */
private def rotate(cells: Seq[Cell]): Seq[Cell] = cells.map(cell => Cell(-cell.y, cell.x))

/** Mirror a footprint around its vertical axis. */
private def flip(cells: Seq[Cell]): Seq[Cell] = cells.map(cell => Cell(-cell.x, cell.y))
