package aoc2026.day04

import aoc2026.util.AocError

/** Parse the list of damaged barcodes, ignoring blank lines. */
def parse(filename: String, input: String): Either[AocError, Seq[Barcode]] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one barcode"))
  else
    lines.foldLeft[Either[AocError, Seq[Barcode]]](Right(Seq.empty)) {
      case (acc, (line, lineNumber)) => acc
          .flatMap(barcodes => parseLine(filename, line, lineNumber).map(barcodes :+ _))
    }
end parse

/** Parse one barcode line into cell colors and illegible cells. */
private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Barcode] =
  line.zipWithIndex.foldLeft[Either[AocError, Seq[Option[Color]]]](Right(Seq.empty)) {
    case (acc, (symbol, index)) => acc
        .flatMap(cells => parseCell(filename, symbol, lineNumber, index + 1).map(cells :+ _))
  }.map(cells => Barcode(cells))

/** Translate one input symbol into a legible color or an illegible cell. */
private def parseCell(
    filename: String,
    symbol: Char,
    lineNumber: Int,
    column: Int,
): Either[AocError, Option[Color]] = symbol match
  case '?'   => Right(None)
  case other => colorFromLetter(other).map(color => Some(color)).toRight(
      AocError.ParseError(filename, s"line $lineNumber column $column: unknown symbol '$other'")
    )
end parseCell
