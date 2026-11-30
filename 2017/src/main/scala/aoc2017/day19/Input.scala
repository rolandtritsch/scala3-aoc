package aoc2017.day19

import aoc2017.util.AocError

/** The routing diagram as a rectangular grid of cells. */
final case class Input(rows: Vector[Vector[Cell]]):
  def height: Int = rows.size

  def width: Int = rows.headOption.map(_.size).getOrElse(0)

  def cellAt(pos: Position): Option[Cell] = Option.when(
    pos.row >= 0 && pos.row < height && pos.col >= 0 && pos.col < width
  )(rows(pos.row)(pos.col))

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toVector
  if lines.isEmpty || lines.forall(_.isEmpty) then
    Left(AocError.ParseError(filename, "expected a routing diagram"))
  else
    val width = lines.map(_.length).max
    lines.zipWithIndex.foldLeft[Either[AocError, Vector[Vector[Cell]]]](Right(Vector.empty)) {
      case (acc, (line, rowIndex)) =>
        for
          rows <- acc
          cells <- parseRow(filename, line, rowIndex)
        yield rows :+ cells.padTo(width, Cell.Empty)
    }.flatMap(rows => validateEntry(filename, rows).map(_ => Input(rows)))
end parse

def parseRow(filename: String, line: String, rowIndex: Int): Either[AocError, Vector[Cell]] = line
  .zipWithIndex
  .foldLeft[Either[AocError, Vector[Cell]]](Right(Vector.empty)) { case (acc, (char, colIndex)) =>
    for
      cells <- acc
      cell <- Cell.fromChar(char).toRight(AocError.ParseError(
        filename,
        s"unexpected character '$char' at row ${rowIndex + 1}, column ${colIndex + 1}",
      ))
    yield cells :+ cell
  }
end parseRow

def validateEntry(filename: String, rows: Vector[Vector[Cell]]): Either[AocError, Unit] =
  val entryCount = rows.head.count(_ != Cell.Empty)
  if entryCount == 1 then Right(())
  else Left(AocError.ParseError(filename, s"expected a single entry point, found $entryCount"))
