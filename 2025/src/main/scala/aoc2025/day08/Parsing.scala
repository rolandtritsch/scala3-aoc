package aoc2025.day08

import aoc2025.util.AocError

/** Parse every `X,Y,Z` junction box position, one per non-blank line. */
def parse(filename: String, input: String): Either[AocError, Playground] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one junction box"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[JunctionBox]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(boxes => parseBox(filename, index + 1, line).map(boxes :+ _))
    }.map(Playground(_))
end parse

/** Parse one `X,Y,Z` triple into a junction box. */
private def parseBox(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, JunctionBox] =
  val parts = line.trim.split(",", -1).toSeq
  if parts.length != 3 then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected X,Y,Z coordinates, got '${line.trim}'")
    )
  else
    parseCoordinate(filename, lineNumber, parts(0)).flatMap { x =>
      parseCoordinate(filename, lineNumber, parts(1)).flatMap { y =>
        parseCoordinate(filename, lineNumber, parts(2)).map(z => JunctionBox(x, y, z))
      }
    }
end parseBox

/** Parse one signed decimal coordinate. */
private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] =
  val trimmed = token.trim
  val digits = if trimmed.startsWith("-") then trimmed.drop(1) else trimmed
  if trimmed.isEmpty || digits.isEmpty || !digits.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate '$token'"))
  else
    trimmed.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: coordinate '$token' out of range"))
end parseCoordinate
