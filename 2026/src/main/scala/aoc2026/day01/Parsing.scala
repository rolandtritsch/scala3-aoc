package aoc2026.day01

import aoc2026.util.AocError

/** Parse the inventory list: one container ID per line, in the order listed. */
def parse(filename: String, input: String): Either[AocError, Seq[ContainerId]] =
  val lines = input.linesIterator.map(_.trim).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one container ID"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[ContainerId]]](Right(Vector.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(ids => parseLine(filename, index + 1, line).map(ids :+ _))
    }
end parse

/** Parse one line as a non-negative integer container ID. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, ContainerId] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if !line.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a non-negative integer: $line"))
  else
    line.toIntOption.map(containerId).toRight(
      AocError.ParseError(filename, s"line $lineNumber: expected a non-negative integer: $line")
    )
end parseLine
