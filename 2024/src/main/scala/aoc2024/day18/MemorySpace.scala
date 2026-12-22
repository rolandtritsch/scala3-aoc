package aoc2024.day18

import aoc2024.util.AocError

/** The side length of the puzzle's memory space (coordinates 0 through 70). */
val memorySize = 71

/** Validated Day18 memory space: its grid size and bytes in falling order. */
final case class MemorySpace(size: Int, bytes: Seq[Position])

/** Parse one `x,y` byte position per line in falling order. */
def parse(filename: String, input: String): Either[AocError, Seq[Position]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one byte position"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Position]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(positions => parseLine(filename, index + 1, line).map(positions :+ _))
    }
end parse

/** Parse one `x,y` line, validating both coordinates as integers within the memory space. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Position] =
  line.split(",", -1).toSeq match
    case Seq(xText, yText) =>
      for
        x <- parseCoordinate(filename, lineNumber, "x", xText)
        y <- parseCoordinate(filename, lineNumber, "y", yText)
      yield Position(x, y)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'x,y'"))
end parseLine

/** Parse one coordinate component, requiring a non-negative integer within the grid bounds. */
private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    axis: String,
    text: String,
): Either[AocError, Int] = text.toIntOption match
  case Some(value) if value >= 0 && value < memorySize => Right(value)
  case Some(_)                                         =>
    Left(AocError.ParseError(filename, s"line $lineNumber: $axis coordinate $text out of bounds"))
  case None =>
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid $axis coordinate '$text'"))
end parseCoordinate
