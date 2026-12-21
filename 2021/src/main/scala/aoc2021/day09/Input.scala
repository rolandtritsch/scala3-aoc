package aoc2021.day09

import aoc2021.util.AocError

/** The validated Day09 input: the submarine's cave heightmap. */
final case class Input(heightmap: Heightmap)
end Input

/** Parse the heightmap rows, rejecting empty, ragged, or non-digit input. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one heightmap row"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Seq[Height]]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          rows <- result
          row <- parseRow(filename, line, index + 1)
        yield rows :+ row
    }.flatMap(validateWidths(filename, _)).map(rows => Input(Heightmap(rows)))
end parse

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Seq[Height]] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one height"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, Seq[Height]]](Right(Seq.empty)) {
      case (result, (char, index)) =>
        for
          heights <- result
          h <- parseHeight(char).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber, column ${index + 1}: invalid height '$char'",
          ))
        yield heights :+ h
    }
end parseRow

private def validateWidths(
    filename: String,
    rows: Seq[Seq[Height]],
): Either[AocError, Seq[Seq[Height]]] = rows.headOption match
  case None        => Left(AocError.ParseError(filename, "expected at least one heightmap row"))
  case Some(first) => rows.zipWithIndex.collectFirst {
      case (row, index) if row.length != first.length => (index + 1, row.length)
    }.fold[Either[AocError, Seq[Seq[Height]]]](Right(rows)) { (lineNumber, width) =>
      Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected width ${first.length}, found $width")
      )
    }
end validateWidths
