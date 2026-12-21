package aoc2021.day05

import aoc2021.util.AocError

/** The validated vent line segments for one day's input. */
final case class Input(segments: Seq[Segment])
end Input

/** Parse every line as `x1,y1 -> x2,y2` and collect the segments in input order. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one vent line"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Segment]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          segments <- result
          segment <- parseSegment(filename, line, index + 1)
        yield segments :+ segment
    }.map(Input.apply)
end parse

private def parseSegment(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Segment] = line.split("->", -1).map(_.trim) match
  case Array(fromText, toText) =>
    for
      from <- parsePoint(filename, fromText, lineNumber)
      to <- parsePoint(filename, toText, lineNumber)
      segment <- validateSegment(filename, lineNumber, Segment(from, to))
    yield segment
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'x1,y1 -> x2,y2'"))
end parseSegment

private def validateSegment(
    filename: String,
    lineNumber: Int,
    segment: Segment,
): Either[AocError, Segment] =
  if hasSupportedSlope(segment) then Right(segment)
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a horizontal, vertical, or 45-degree diagonal segment",
    ))
end validateSegment

private def parsePoint(filename: String, text: String, lineNumber: Int): Either[AocError, Point] =
  text.split(",", -1).map(_.trim) match
    case Array(xText, yText) =>
      for
        x <- parseCoordinate(filename, xText, lineNumber)
        y <- parseCoordinate(filename, yText, lineNumber)
      yield Point(x, y)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'x,y' in '$text'"))
end parsePoint

private def parseCoordinate(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, Int] = text.toIntOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate '$text'"))
end parseCoordinate
