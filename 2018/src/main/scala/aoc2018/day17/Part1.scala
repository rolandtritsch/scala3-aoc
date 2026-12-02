package aoc2018.day17

/** The spring emits water at `x = 500`, and the scan starts at `y = 0`. */
private val SpringX = 500

/** @return the number of tiles reachable by water between the scan's lowest and highest clay. */
def part1(input: Input): Int =
  val grid = buildGrid(input)
  flow(grid, SpringX, 0)
  grid.reachedCount(input.minY, input.maxY)

/** Build the padded grid and draw the clay veins onto it. */
private def buildGrid(input: Input): Grid =
  val xs = input.veins.flatMap {
    case Vein.Vertical(x, _, _)     => Seq(x)
    case Vein.Horizontal(_, x1, x2) => Seq(x1, x2)
  }
  val grid = Grid(xs.min - 1, xs.max + 1, 0, input.maxY + 1)
  grid.addClay(input.veins)
  grid
end buildGrid

/** Pour water into `(x, y)` from above, returning whether the cell becomes a solid floor.
  *
  * Water falls while the cell below is sand, then spreads sideways where a clay or settled floor
  * blocks it. A cell is settled only when both spread directions end at a wall; water that reaches
  * flowing water below (or the scan's bottom) keeps flowing, so it never becomes a wall itself.
  */
private def flow(grid: Grid, x: Int, y: Int): Boolean =
  if y > grid.maxScanY then false
  else
    grid.cell(x, y) match
      case Cell.Clay | Cell.Settled => true
      case Cell.Flowing             => false
      case Cell.Sand                =>
        grid.set(x, y, Cell.Flowing)
        if flow(grid, x, y + 1) then
          (spread(grid, x, y, -1), spread(grid, x, y, 1)) match
            case (Some(lo), Some(hi)) =>
              settleSpan(grid, y, lo, hi)
              true
            case _ => false
        else false
end flow

/** Spread flowing water sideways from `(x, y)`, returning the wall column when a wall is reached.
  */
private def spread(grid: Grid, x: Int, y: Int, dx: Int): Option[Int] =
  val nextX = x + dx
  if !grid.inBounds(nextX, y) then None
  else
    grid.cell(nextX, y) match
      case Cell.Clay | Cell.Settled => Some(nextX)
      case Cell.Flowing             => None
      case Cell.Sand                =>
        grid.set(nextX, y, Cell.Flowing)
        grid.below(nextX, y) match
          case Cell.Sand => if flow(grid, nextX, y + 1) then spread(grid, nextX, y, dx) else None
          case Cell.Clay | Cell.Settled => spread(grid, nextX, y, dx)
          case Cell.Flowing             => None
end spread

/** Settle the flowing cells in `row` strictly between the two wall columns. */
private def settleSpan(grid: Grid, row: Int, lo: Int, hi: Int): Unit =
  for x <- (lo + 1) until hi if grid.cell(x, row) == Cell.Flowing do grid.set(x, row, Cell.Settled)
