package aoc2019.day20

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** A position in the grid. */
final case class Pos(x: Int, y: Int)

/** A parsed maze with all portal locations. */
final case class Maze(
    grid: Vector[Vector[Char]],
    start: Pos,
    end: Pos,
    portals: Map[String, (Pos, Pos)],
)

/** Load and validate Day20 input. */
def readFile(filename: String): ZIO[Any, AocError, Maze] = readResource(filename)(parse)

/** Parse the donut maze from its ASCII representation. */
def parse(filename: String, input: String): Either[AocError, Maze] =
  val grid = input.linesIterator.toVector.map(_.toVector)

  // Find all labels and their portal positions
  val labelPositions = scala.collection.mutable.ListBuffer.empty[(String, Pos)]

  val height = grid.length
  val width = if height > 0 then grid.head.length else 0

  for
    y <- 0 until height
    x <- 0 until width
  do
    val ch = grid(y)(x)
    if ch >= 'A' && ch <= 'Z' then
      // Check horizontal label: two letters side by side
      if x + 1 < width && grid(y)(x + 1) >= 'A' && grid(y)(x + 1) <= 'Z' then
        val label = s"$ch${grid(y)(x + 1)}"
        // Portal is at the adjacent walkable tile
        if x > 0 && grid(y)(x - 1) == '.' then labelPositions += (label -> Pos(x - 1, y))
        else if x + 2 < width && grid(y)(x + 2) == '.' then
          labelPositions += (label -> Pos(x + 2, y))

      // Check vertical label: two letters stacked
      if y + 1 < height && grid(y + 1)(x) >= 'A' && grid(y + 1)(x) <= 'Z' then
        val label = s"$ch${grid(y + 1)(x)}"
        // Portal is at the adjacent walkable tile
        if y > 0 && grid(y - 1)(x) == '.' then labelPositions += (label -> Pos(x, y - 1))
        else if y + 2 < height && grid(y + 2)(x) == '.' then
          labelPositions += (label -> Pos(x, y + 2))

  // Build portal map
  val grouped = labelPositions.groupBy(_._1).view.mapValues(_.map(_._2).toList).toMap

  val startOpt = grouped.get("AA").flatMap(_.headOption)
  val endOpt = grouped.get("ZZ").flatMap(_.headOption)

  for
    start <- startOpt.toRight(AocError.ParseError(filename, "missing AA label"))
    end <- endOpt.toRight(AocError.ParseError(filename, "missing ZZ label"))
  yield
    val portals = grouped.collect {
      case (label, positions) if label != "AA" && label != "ZZ" && positions.size == 2 =>
        label -> (positions.head, positions.last)
    }
    Maze(grid, start, end, portals)
  end for
end parse
