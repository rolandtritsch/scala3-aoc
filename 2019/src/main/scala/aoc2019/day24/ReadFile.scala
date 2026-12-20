package aoc2019.day24

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** A single cell on the 5x5 grid. */
enum Cell:
  case Bug
  case Empty
end Cell

/** A 5x5 grid layout of bugs and empty spaces, stored row-major as a single vector of 25 cells. */
final case class Grid(cells: Vector[Cell]):

  /** The number of adjacent bugs for a tile at (row, col). Tiles on the edges have fewer than four
    * adjacent tiles; missing tiles count as empty space.
    */
  def adjacentBugs(row: Int, col: Int): Int =
    val deltas = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
    deltas.count: (dr, dc) =>
      val r = row + dr
      val c = col + dc
      r >= 0 && r < 5 && c >= 0 && c < 5 && cells(r * 5 + c) == Cell.Bug
  end adjacentBugs

  /** Compute the next minute's grid by applying the rules simultaneously. */
  def next: Grid =
    val newCells = cells.zipWithIndex.map: (cell, idx) =>
      val row = idx / 5
      val col = idx % 5
      val adj = adjacentBugs(row, col)
      cell match
        case Cell.Bug   => if adj == 1 then Cell.Bug else Cell.Empty
        case Cell.Empty => if adj == 1 || adj == 2 then Cell.Bug else Cell.Empty
    Grid(newCells)
  end next

  /** Compute the biodiversity rating: sum of 2^tile_index for tiles with bugs. */
  def biodiversityRating: Long = cells.zipWithIndex.foldLeft(0L) { case (acc, (cell, idx)) =>
    cell match
      case Cell.Bug   => acc + (1L << idx)
      case Cell.Empty => acc
  }

end Grid

/** Load and validate Day24 input. */
def readFile(filename: String): ZIO[Any, AocError, Grid] = readResource(filename)(parse)

/** Parse the 5x5 character grid into a Grid. */
def parse(filename: String, input: String): Either[AocError, Grid] =
  val lines = input.trim.linesIterator.toSeq
  if lines.length != 5 then
    Left(AocError.ParseError(filename, s"expected 5 lines, got ${lines.length}"))
  else
    val cells: Seq[Either[AocError, Cell]] = lines.zipWithIndex.flatMap: (line, row) =>
      if line.length != 5 then
        Seq(Left(
          AocError.ParseError(filename, s"line $row: expected 5 characters, got ${line.length}")
        ))
      else
        line.zipWithIndex.map: (ch, col) =>
          ch match
            case '#' => Right(Cell.Bug)
            case '.' => Right(Cell.Empty)
            case _   =>
              Left(AocError.ParseError(filename, s"unexpected character '$ch' at ($row, $col)"))
    val (errors, goodCells) = cells.partitionMap(identity)
    if errors.nonEmpty then Left(errors.head) else Right(Grid(goodCells.toVector))
end parse
