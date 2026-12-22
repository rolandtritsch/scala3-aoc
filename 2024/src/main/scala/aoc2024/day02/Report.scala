package aoc2024.day02

import aoc2024.util.AocError

/** One validated reactor report: its levels in the order read from the input. */
final case class Report(levels: Seq[Int])

/** Parse whitespace-separated levels, one report per non-blank line. */
def parse(filename: String, input: String): Either[AocError, Seq[Report]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one report"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Report]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(reports => parseLine(filename, index + 1, line).map(report => reports :+ report))
    }
end parse

/** Parse one line into a report of at least one level. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Report] =
  val fields = line.trim.split("\\s+").toSeq
  fields.zipWithIndex.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) {
    case (acc, (text, column)) => acc
        .flatMap(levels => parseLevel(filename, lineNumber, column + 1, text).map(levels :+ _))
  }.map(Report.apply)
end parseLine

/** Parse one integer level, reporting the offending text. */
private def parseLevel(
    filename: String,
    lineNumber: Int,
    column: Int,
    text: String,
): Either[AocError, Int] = text.toIntOption.toRight(
  AocError.ParseError(filename, s"line $lineNumber: invalid level '$text' at column $column")
)
end parseLevel
