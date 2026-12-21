package aoc2022.day14

import aoc2022.util.AocError

/** Parse and validate every rock path in the scan. */
def parse(filename: String, input: String): Either[AocError, RockScan] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Set[Point]]](Right(Set.empty)) { case (acc, (line, index)) =>
    for
      rocks <- acc
      path <- parsePath(filename, index + 1, line)
    yield rocks ++ path
  }.map(RockScan.apply)
end parse

/** Parse one path line into every rock point its segments cover. */
private def parsePath(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Set[Point]] =
  if line.trim.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty path"))
  else
    val tokens = line.split("->", -1).toSeq.map(_.trim)
    for
      points <- tokens.zipWithIndex
        .foldLeft[Either[AocError, Seq[Point]]](Right(Seq.empty)) { case (acc, (token, index)) =>
          for
            seen <- acc
            point <- parsePoint(filename, lineNumber, token)
          yield seen :+ point
        }
      segments <- points.zip(points.drop(1))
        .foldLeft[Either[AocError, Seq[Set[Point]]]](Right(Seq.empty)) { case (acc, (from, to)) =>
          for
            seen <- acc
            segment <- parseSegment(filename, lineNumber, from, to)
          yield seen :+ segment
        }
    yield (points.map(Set(_)) ++ segments).flatten.toSet
end parsePath

/** Parse one `x,y` coordinate token. */
private def parsePoint(filename: String, lineNumber: Int, token: String): Either[AocError, Point] =
  token.split(",", -1).toSeq match
    case Seq(xText, yText) => (xText.trim.toIntOption, yText.trim.toIntOption) match
        case (Some(x), Some(y)) if x >= 0 && y >= 0 => Right(Point(x, y))
        case _                                      =>
          Left(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate '$token'"))
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate '$token'"))
end parsePoint

/** Expand one horizontal or vertical rock segment into its points. */
private def parseSegment(
    filename: String,
    lineNumber: Int,
    from: Point,
    to: Point,
): Either[AocError, Set[Point]] =
  if from.x == to.x then Right(inclusive(from.y, to.y).map(y => Point(from.x, y)).toSet)
  else if from.y == to.y then Right(inclusive(from.x, to.x).map(x => Point(x, from.y)).toSet)
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: segment ${pointText(from)} -> ${pointText(to)} is diagonal",
    ))
end parseSegment

/** Inclusive integer range between two endpoints. */
private def inclusive(a: Int, b: Int): Range = math.min(a, b) to math.max(a, b)
