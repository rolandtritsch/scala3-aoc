package aoc2017.day21

/** The program's starting pattern, given in the puzzle statement. */
val startGrid: Grid = Grid.fromPattern(".#./..#/###").get

/** The number of enhancement iterations the first part runs. */
val part1Iterations: Int = 5

/** How many pixels are on after running the enhancement five times. */
def part1(book: RuleBook): Int = onCountAfter(book, startGrid, part1Iterations)

/** Run the enhancement for `iterations` rounds and count the pixels that stay on. */
def onCountAfter(book: RuleBook, grid: Grid, iterations: Int): Int = enhance(grid, book, iterations)
  .onCount

/** Apply `iterations` rounds of enhancement to a grid.
  *
  * Each round splits the grid into 2x2 or 3x3 blocks (whichever divides the size evenly), enhances
  * each block through the rule book, and joins the enlarged blocks back together.
  */
def enhance(grid: Grid, book: RuleBook, iterations: Int): Grid = (0 until iterations)
  .foldLeft(grid)((current, _) => enhanceOnce(current, book))

/** One round of enhancement. */
def enhanceOnce(grid: Grid, book: RuleBook): Grid =
  val step = if grid.size % 2 == 0 then 2 else 3
  val blocksPerSide = grid.size / step
  val blocks =
    for
      blockRow <- 0 until blocksPerSide
      blockCol <- 0 until blocksPerSide
      block = subGrid(grid, step, blockRow, blockCol)
      out = book.enhance(block).getOrElse(block)
    yield out
  joinBlocks(blocks.toVector, blocksPerSide)
end enhanceOnce

/** Extract a `step` x `step` block at the given block coordinates. */
def subGrid(grid: Grid, step: Int, blockRow: Int, blockCol: Int): Grid =
  val top = blockRow * step
  val left = blockCol * step
  Grid(
    (top until top + step).map(row => (left until left + step).map(grid.rows(row)).toVector)
      .toVector
  )
end subGrid

/** Join the enhanced blocks back into a single square grid, row-major in the input order. */
def joinBlocks(blocks: Vector[Grid], blocksPerSide: Int): Grid =
  val outSize = blocks.head.size
  Grid((0 until blocksPerSide * outSize).map { row =>
    val blockRow = row / outSize
    val inBlockRow = row % outSize
    (0 until blocksPerSide)
      .flatMap(blockCol => blocks(blockRow * blocksPerSide + blockCol).rows(inBlockRow)).toVector
  }.toVector)
end joinBlocks
