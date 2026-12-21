package aoc2021.day25

import aoc2021.util.AocError

/** A validated Day25 input: the starting seafloor map. */
final case class Input(floor: SeaFloor)
end Input

/** Parse the seafloor map into cells, rejecting empty, ragged, or unexpected input. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toVector
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one seafloor row"))
  else
    for
      rows <- lines.zipWithIndex
        .foldLeft[Either[AocError, Vector[Vector[Cell]]]](Right(Vector.empty)) {
          case (result, (line, index)) =>
            for
              parsed <- result
              row <- parseRow(filename, line, index + 1)
            yield parsed :+ row
        }
      floor <- buildFloor(filename, rows)
    yield Input(floor)
end parse

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Vector[Cell]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, Vector[Cell]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          cells <- result
          cell <- parseCell(symbol).toRight(
            AocError
              .ParseError(filename, s"line $lineNumber, column ${index + 1}: unexpected '$symbol'")
          )
        yield cells :+ cell
    }
end parseRow

private def buildFloor(filename: String, rows: Vector[Vector[Cell]]): Either[AocError, SeaFloor] =
  rows.headOption match
    case None        => Left(AocError.ParseError(filename, "expected at least one seafloor row"))
    case Some(first) =>
      if rows.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "all seafloor rows must have the same width"))
      else Right(SeaFloor(first.length, rows.length, rows.flatten))
end buildFloor
