package aoc2017.day22

import aoc2017.util.AocError

/** The initial state of the island-infested grid cluster, as a rectangular map of node locations.
  *
  * `true` marks an infected (`#`) node and `false` a clean (`.`) node. Every node outside the
  * rectangle is clean.
  */
final case class Graph(rows: Vector[Vector[Boolean]]):
  /** The number of rows in the initial map. */
  def height: Int = rows.size

  /** The number of columns in the initial map (all rows share the same width). */
  def width: Int = rows.headOption.map(_.size).getOrElse(0)

  /** The coordinates of every initially infected node, centred on the starting node `(0, 0)`. */
  def infectedPositions: Set[Position] =
    val centerRow = height / 2
    val centerCol = width / 2
    val positions =
      for
        row <- rows.indices
        col <- rows(row).indices if rows(row)(col)
      yield Position(row - centerRow, col - centerCol)
    positions.toSet
  end infectedPositions

end Graph

def parse(filename: String, input: String): Either[AocError, Graph] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a node map"))
  else
    val width = lines.head.length
    lines.zipWithIndex.foldLeft[Either[AocError, Vector[Vector[Boolean]]]](Right(Vector.empty)) {
      case (acc, (line, index)) =>
        for
          rows <- acc
          cells <- parseRow(filename, line, index + 1, width)
        yield rows :+ cells
    }.map(Graph(_))
end parse

private def parseRow(
    filename: String,
    line: String,
    rowNumber: Int,
    expectedWidth: Int,
): Either[AocError, Vector[Boolean]] =
  if line.length != expectedWidth then
    Left(
      AocError
        .ParseError(filename, s"row $rowNumber has width ${line.length}, expected $expectedWidth")
    )
  else
    line.indices.foldLeft[Either[AocError, Vector[Boolean]]](Right(Vector.empty)) { (acc, index) =>
      for
        cells <- acc
        cell <- nodeFromChar(line(index)).toRight(AocError.ParseError(
          filename,
          s"unexpected character '${line(index)}' at row $rowNumber, column ${index + 1}",
        ))
      yield cells :+ cell
    }
end parseRow

private def nodeFromChar(char: Char): Option[Boolean] =
  if char == '#' then Some(true) else Option.when(char == '.')(false)
