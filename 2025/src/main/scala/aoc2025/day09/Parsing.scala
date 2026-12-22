package aoc2025.day09

import aoc2025.util.AocError

/** Parse every `X,Y` red tile position, one per non-blank line. */
def parse(filename: String, input: String): Either[AocError, Floor] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one red tile"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Tile]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(tiles => parseTile(filename, index + 1, line).map(tiles :+ _))
    }.map(Floor(_))
end parse

/** Parse one `X,Y` pair into a red tile. */
private def parseTile(filename: String, lineNumber: Int, line: String): Either[AocError, Tile] =
  val parts = line.trim.split(",", -1).toSeq
  if parts.length != 2 then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected X,Y coordinates, got '${line.trim}'")
    )
  else
    parseCoordinate(filename, lineNumber, parts(0))
      .flatMap(x => parseCoordinate(filename, lineNumber, parts(1)).map(y => Tile(x, y)))
end parseTile

/** Parse one non-negative decimal coordinate. */
private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] =
  val trimmed = token.trim
  if trimmed.isEmpty || !trimmed.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate '$token'"))
  else
    trimmed.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: coordinate '$token' out of range"))
end parseCoordinate
