package aoc2024.day01

import aoc2024.util.AocError

/** A validated pair of equally sized left and right location-ID lists. */
final case class LocationLists(left: Seq[Long], right: Seq[Long])

/** Parse whitespace-separated left/right location-ID pairs, one per line. */
def parse(filename: String, input: String): Either[AocError, LocationLists] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one location pair"))
  else
    lines.zipWithIndex
      .foldLeft[Either[AocError, (Seq[Long], Seq[Long])]](Right((Seq.empty, Seq.empty))) {
        case (acc, (line, index)) => acc.flatMap { (left, right) =>
            parseLine(filename, index + 1, line).map(pair => (left :+ pair._1, right :+ pair._2))
          }
      }.map(LocationLists.apply)
end parse

/** Parse one line into its left and right location IDs. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, (Long, Long)] = line.trim.split("\\s+").toSeq match
  case Seq(leftText, rightText) =>
    for
      left <- parseId(filename, lineNumber, leftText)
      right <- parseId(filename, lineNumber, rightText)
    yield (left, right)
  case fields => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected two location IDs, found ${fields.length}",
    ))
end parseLine

/** Parse one non-negative location ID, reporting the offending text. */
private def parseId(filename: String, lineNumber: Int, text: String): Either[AocError, Long] = text
  .toLongOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid location ID '$text'"))
