package aoc2018.day18

import aoc2018.util.AocError

/** A rectangular lumber collection area; `grid(row)(col)` holds the acre at `row`, `col`. */
final case class Area(grid: Vector[Vector[Cell]]):
  def height: Int = grid.size

  def width: Int = grid.headOption.fold(0)(_.size)

  def cellAt(row: Int, col: Int): Cell = grid(row)(col)

  def count(target: Cell): Int = grid.iterator.flatten.count(_ == target)

/** Parse the puzzle input: a non-empty, rectangular grid of `.`, `|`, and `#` acre symbols. */
def parse(filename: String, input: String): Either[AocError, Area] =
  val rows = input.linesIterator.toVector
  if rows.isEmpty then Left(AocError.ParseError(filename, "expected at least one row of acres"))
  else
    val first = rows.head
    parseRow(filename, first, 1).flatMap { firstRow =>
      if firstRow.isEmpty then Left(AocError.ParseError(filename, "line 1: empty row"))
      else
        rows.tail.zipWithIndex
          .foldLeft[Either[AocError, Vector[Vector[Cell]]]](Right(Vector(firstRow))) {
            case (acc, (line, offset)) =>
              val lineNumber = offset + 2
              for
                collected <- acc
                row <- parseRow(filename, line, lineNumber)
                _ <-
                  if row.size == firstRow.size then Right(())
                  else
                    Left(AocError.ParseError(
                      filename,
                      s"line $lineNumber: row width ${row.size} does not match ${firstRow.size}",
                    ))
              yield collected :+ row
          }.map(Area.apply)
    }
end parse

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Vector[Cell]] = line
  .foldLeft[Either[AocError, Vector[Cell]]](Right(Vector.empty)) { (acc, symbol) =>
    for
      cells <- acc
      cell <- cellFromChar(symbol)
        .toRight(AocError.ParseError(filename, s"line $lineNumber: unexpected acre '$symbol'"))
    yield cells :+ cell
  }
end parseRow

private val acreSymbols: Map[Char, Cell] =
  Map('.' -> Cell.Open, '|' -> Cell.Trees, '#' -> Cell.Lumberyard)

private def cellFromChar(symbol: Char): Option[Cell] = acreSymbols.get(symbol)

/** The acre states of every adjacent acre (up to eight, fewer along the edges). */
private def neighbors(area: Area, row: Int, col: Int): Seq[Cell] =
  for
    dr <- -1 to 1
    dc <- -1 to 1 if dr != 0 || dc != 0
    r = row + dr
    c = col + dc if r >= 0 && r < area.height && c >= 0 && c < area.width
  yield area.cellAt(r, c)
end neighbors

/** Advance every acre one minute, using the previous state of all acres simultaneously. */
def next(area: Area): Area =
  val updated = area.grid.zipWithIndex
    .map((row, r) => row.zipWithIndex.map((cell, c) => nextCell(cell, neighbors(area, r, c))))
  Area(updated)

private def nextCell(cell: Cell, adjacent: Seq[Cell]): Cell =
  val trees = adjacent.count(_ == Cell.Trees)
  val lumber = adjacent.count(_ == Cell.Lumberyard)
  cell match
    case Cell.Open       => if trees >= 3 then Cell.Trees else Cell.Open
    case Cell.Trees      => if lumber >= 3 then Cell.Lumberyard else Cell.Trees
    case Cell.Lumberyard => if lumber >= 1 && trees >= 1 then Cell.Lumberyard else Cell.Open
end nextCell
