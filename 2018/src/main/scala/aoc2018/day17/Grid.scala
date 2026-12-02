package aoc2018.day17

/** A mutable grid over the rectangle `xFrom..xTo` by `yFrom..yTo`, holding the scan's clay and the
  * water it contains. `Array` gives O(1) random access for the hundreds of thousands of cells the
  * water traversal visits; it is a `val` over a mutable collection, not a `var`.
  */
final class Grid(val xFrom: Int, val xTo: Int, val yFrom: Int, val yTo: Int):

  /** The row of the lowest clay in the scan. The grid extends one row beyond it so that `below`
    * always has a neighbour to read; water past this row falls forever and is not counted.
    */
  val maxScanY: Int = yTo - 1

  private val width = xTo - xFrom + 1

  private val cells: Array[Cell] = Array.fill(width * (yTo - yFrom + 1))(Cell.Sand)

  private def index(x: Int, y: Int): Int = (y - yFrom) * width + (x - xFrom)

  def inBounds(x: Int, y: Int): Boolean = x >= xFrom && x <= xTo && y >= yFrom && y <= yTo

  def cell(x: Int, y: Int): Cell = cells(index(x, y))

  def set(x: Int, y: Int, cell: Cell): Unit = cells(index(x, y)) = cell

  /** The cell directly below `(x, y)`. Below the grid's bottom row water keeps falling, so it reads
    * as sand; columns never reach the grid's left or right edge.
    */
  def below(x: Int, y: Int): Cell = if y >= yTo then Cell.Sand else cells(index(x, y + 1))

  /** Draw the clay veins, clipping to the grid (a vein cannot reach beyond the padded bounds). */
  def addClay(veins: Seq[Vein]): Unit = veins.foreach {
    case Vein.Vertical(x, y1, y2)   => for y <- y1 to y2 if inBounds(x, y) do set(x, y, Cell.Clay)
    case Vein.Horizontal(y, x1, x2) => for x <- x1 to x2 if inBounds(x, y) do set(x, y, Cell.Clay)
  }

  /** Count tiles reached by water (flowing or settled) between `minY` and `maxY` inclusive. */
  def reachedCount(minY: Int, maxY: Int): Int = (for
    y <- minY to maxY
    x <- xFrom to xTo if cell(x, y) == Cell.Flowing || cell(x, y) == Cell.Settled
  yield 1).size

  /** Count settled water tiles between `minY` and `maxY` inclusive (used by part 2). */
  def settledCount(minY: Int, maxY: Int): Int = (for
    y <- minY to maxY
    x <- xFrom to xTo if cell(x, y) == Cell.Settled
  yield 1).size
