package aoc2021.day15

import scala.annotation.tailrec
import scala.collection.mutable.PriorityQueue

/** The four orthogonal moves between cave positions. */
private val expandedMoves: Seq[(Int, Int)] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))

/** Order candidate positions by increasing total risk (distances are stored negated). */
private val expandedCandidateOrdering: Ordering[(Int, Int, Int)] = Ordering
  .by[(Int, Int, Int), Int](_._1)

/** Risk level at a position in the five-times larger cave.
  *
  * Each tile to the right or downward raises every risk level in the base tile by 1, wrapping from
  * 9 back to 1.
  */
private def expandedRisk(
    grid: IndexedSeq[IndexedSeq[RiskLevel]],
    rowCount: Int,
    columnCount: Int,
    row: Int,
    column: Int,
): Int =
  val tileRow = row / rowCount
  val tileColumn = column / columnCount
  val baseRisk = riskLevelValue(grid(row % rowCount)(column % columnCount))
  ((baseRisk - 1 + tileRow + tileColumn) % 9) + 1
end expandedRisk

/** Find the lowest total risk of a path through the five-times larger cave.
  *
  * Dijkstra's algorithm over the expanded grid. `best` stores the lowest total risk known so far
  * for each position; stale queue entries are skipped when they no longer match `best`.
  */
def part2(input: Input): Int =
  val grid = input.grid
  val baseRowCount = grid.length
  val baseColumnCount = grid.headOption.fold(0)(_.length)
  val rowCount = baseRowCount * 5
  val columnCount = baseColumnCount * 5
  val best = Array.fill(rowCount, columnCount)(Int.MaxValue)
  best(0)(0) = 0
  val queue = PriorityQueue.empty[(Int, Int, Int)](using expandedCandidateOrdering)
  queue.enqueue((0, 0, 0))
  val targetRow = rowCount - 1
  val targetColumn = columnCount - 1

  @tailrec
  def loop(): Int =
    if queue.isEmpty then best(targetRow)(targetColumn)
    else
      val (negDistance, row, column) = queue.dequeue()
      val distance = -negDistance
      if distance != best(row)(column) then loop()
      else if row == targetRow && column == targetColumn then distance
      else
        expandedMoves.foreach { case (rowOffset, columnOffset) =>
          val nextRow = row + rowOffset
          val nextColumn = column + columnOffset
          if nextRow >= 0 && nextRow < rowCount && nextColumn >= 0 && nextColumn < columnCount then
            val nextDistance = distance +
              expandedRisk(grid, baseRowCount, baseColumnCount, nextRow, nextColumn)
            if nextDistance < best(nextRow)(nextColumn) then
              best(nextRow)(nextColumn) = nextDistance
              queue.enqueue((-nextDistance, nextRow, nextColumn))
            else ()
          else ()
        }
        loop()
  end loop

  loop()
end part2
