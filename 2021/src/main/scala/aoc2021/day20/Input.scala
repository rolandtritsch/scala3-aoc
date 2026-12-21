package aoc2021.day20

import aoc2021.util.AocError

/** A validated Day20 input: the enhancement algorithm and the starting image. */
final case class Input(algorithm: EnhancementTable, image: Image)
end Input

/** Parse the algorithm (a single line or wrapped over lines), a blank separator, and the image. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  val (algorithmLines, rest) = lines.span(_.nonEmpty)
  val imageLines = rest.dropWhile(_.isEmpty)
  for
    algorithm <- parseAlgorithm(filename, algorithmLines.mkString)
    image <- parseImage(filename, imageLines)
  yield Input(algorithm, image)
end parse

private def parseAlgorithm(filename: String, line: String): Either[AocError, EnhancementTable] =
  line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[Pixel]]](Right(Vector.empty)) {
    case (result, (symbol, index)) =>
      for
        pixels <- result
        pixel <- parsePixel(symbol).toRight(
          AocError.ParseError(filename, s"algorithm column ${index + 1}: unexpected '$symbol'")
        )
      yield pixels :+ pixel
  }.flatMap { entries =>
    if entries.length != 512 then
      Left(AocError.ParseError(
        filename,
        s"enhancement algorithm must have 512 entries, found ${entries.length}",
      ))
    else Right(EnhancementTable(entries))
  }
end parseAlgorithm

private def parseImage(filename: String, lines: Seq[String]): Either[AocError, Image] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one image row"))
  else
    lines.zipWithIndex
      .foldLeft[Either[AocError, IndexedSeq[IndexedSeq[Pixel]]]](Right(Vector.empty)) {
        case (result, (line, index)) =>
          for
            rows <- result
            row <- parseImageRow(filename, line, index + 1)
          yield rows :+ row
      }.flatMap(rows => buildImage(filename, rows))
end parseImage

private def parseImageRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, IndexedSeq[Pixel]] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"image line $lineNumber: empty row"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, IndexedSeq[Pixel]]](Right(Vector.empty)) {
      case (result, (symbol, index)) =>
        for
          pixels <- result
          pixel <- parsePixel(symbol).toRight(AocError.ParseError(
            filename,
            s"image line $lineNumber, column ${index + 1}: unexpected '$symbol'",
          ))
        yield pixels :+ pixel
    }
end parseImageRow

private def buildImage(
    filename: String,
    rows: IndexedSeq[IndexedSeq[Pixel]],
): Either[AocError, Image] = rows.headOption match
  case None           => Left(AocError.ParseError(filename, "expected at least one image row"))
  case Some(firstRow) =>
    if rows.exists(_.length != firstRow.length) then
      Left(AocError.ParseError(filename, "all image rows must have the same length"))
    else
      val lit = (for
        (row, rowIndex) <- rows.zipWithIndex
        (pixel, columnIndex) <- row.zipWithIndex if pixel == Pixel.Light
      yield Coordinate(rowIndex, columnIndex)).toSet
      Right(Image(lit, Pixel.Dark, 0, rows.length - 1, 0, firstRow.length - 1))
end buildImage
