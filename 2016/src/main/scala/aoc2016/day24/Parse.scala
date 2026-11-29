package aoc2016.day24

import aoc2016.util.AocError

/** Parse the duct layout into validated cells and landmarks ordered by label. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "empty duct layout"))
  else
    val width = lines.head.length
    val collected = lines.zipWithIndex
      .foldLeft[Either[AocError, (Vector[Vector[Cell]], Vector[Landmark])]](Right(
        (Vector.empty, Vector.empty)
      )) { case (result, (line, rowIndex)) =>
        for
          (rows, landmarks) <- result
          parsed <- parseRow(filename, line, rowIndex + 1, width)
        yield (rows :+ parsed.cells, landmarks ++ parsed.landmarks)
      }
    collected.flatMap { case (rows, landmarks) =>
      validate(filename, landmarks).map(sorted => Input(rows, sorted))
    }
end parse

/** Parse one grid line, requiring it to match the layout width. */
private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
    width: Int,
): Either[AocError, Row] =
  if line.length != width then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected width $width, found ${line.length}")
    )
  else
    line.zipWithIndex.foldLeft[Either[AocError, Row]](Right(Row(Vector.empty, Vector.empty))) {
      case (result, (symbol, columnIndex)) =>
        for
          row <- result
          parsed <- parseCell(filename, symbol, lineNumber, columnIndex + 1)
        yield Row(row.cells :+ parsed.cell, row.landmarks ++ parsed.landmark)
    }
end parseRow

/** Translate one input symbol into an open/wall cell and an optional landmark. */
private def parseCell(
    filename: String,
    symbol: Char,
    lineNumber: Int,
    columnNumber: Int,
): Either[AocError, ParsedCell] =
  if symbol == '#' then Right(ParsedCell(Cell.Wall, None))
  else if symbol == '.' then Right(ParsedCell(Cell.Open, None))
  else if symbol >= '0' && symbol <= '9' then
    val position = Coordinate(lineNumber - 1, columnNumber - 1)
    Right(ParsedCell(Cell.Open, Some(Landmark(symbol - '0', position))))
  else
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber column $columnNumber: '$symbol' is not a tile")
    )
end parseCell

/** Require a start landmark and labels forming exactly `0` through `n - 1`. */
private def validate(
    filename: String,
    landmarks: Vector[Landmark],
): Either[AocError, Vector[Landmark]] =
  val sorted = landmarks.sortBy(_.label)
  val labels = sorted.map(_.label)
  if labels.isEmpty then Left(AocError.ParseError(filename, "no numbered landmarks"))
  else if labels.head != 0 then Left(AocError.ParseError(filename, "missing start landmark 0"))
  else if labels != (0 until labels.size).toVector then
    Left(AocError.ParseError(filename, "landmark labels must be exactly 0 through n-1"))
  else Right(sorted)
end validate
