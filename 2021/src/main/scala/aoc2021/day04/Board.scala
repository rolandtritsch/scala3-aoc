package aoc2021.day04

/** A validated 5x5 bingo board stored row by row. */
final case class Board(rows: Vector[Vector[Int]])
end Board

/** Whether any row or column of the board is completely marked. */
def hasWinningLine(board: Board, called: Set[Int]): Boolean =
  val rows = board.rows
  val columns = rows.transpose
  rows.exists(_.forall(called.contains)) || columns.exists(_.forall(called.contains))

/** Sum of the board's numbers that have not been called. */
def unmarkedSum(board: Board, called: Set[Int]): Long = board.rows.iterator.flatten
  .filterNot(called.contains).map(_.toLong).sum
