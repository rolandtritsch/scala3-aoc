package aoc2021.day15

import scala.annotation.tailrec
import scala.collection.mutable.PriorityQueue

/** The four orthogonal moves between cave positions. */
private val moves: Seq[(Int, Int)] = Seq((-1, 0), (1, 0), (0, -1), (0, 1))

/** Order candidate positions by increasing total risk (distances are stored negated). */
private val candidateOrdering: Ordering[(Int, Int, Int)] = Ordering.by[(Int, Int, Int), Int](_._1)

/** Find the lowest total risk of a path from the top-left to the bottom-right position.
  *
  * Dijkstra's algorithm with a priority queue. `best` stores the lowest total risk known so far for
  * each position; stale queue entries are skipped when they no longer match `best`.
  */
def part1(input: Input): Int =
  val grid = input.grid
  val rowCount = grid.length
  val columnCount = grid.headOption.fold(0)(_.length)
  val best = Array.fill(rowCount, columnCount)(Int.MaxValue)
  best(0)(0) = 0
  val queue = PriorityQueue.empty[(Int, Int, Int)](using candidateOrdering)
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
        moves.foreach { case (rowOffset, columnOffset) =>
          val nextRow = row + rowOffset
          val nextColumn = column + columnOffset
          if nextRow >= 0 && nextRow < rowCount && nextColumn >= 0 && nextColumn < columnCount then
            val nextDistance = distance + riskLevelValue(grid(nextRow)(nextColumn))
            if nextDistance < best(nextRow)(nextColumn) then
              best(nextRow)(nextColumn) = nextDistance
              queue.enqueue((-nextDistance, nextRow, nextColumn))
        }
        loop()
  end loop

  loop()
end part1
