package aoc2021.day13

import aoc2021.util.AocError

/** Parse the dot coordinates, a blank separator, and one fold instruction per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  val separator = lines.indexWhere(_.isEmpty)
  if separator < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between dots and folds"))
  else
    val dotLines = lines.take(separator)
    val foldLines = lines.drop(separator + 1).filterNot(_.isEmpty)
    for
      dots <- parseDots(filename, dotLines)
      folds <- parseFolds(filename, foldLines)
    yield Input(dots, folds)
end parse

private def parseDots(filename: String, lines: Seq[String]): Either[AocError, Set[Point]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one dot"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Set[Point]]](Right(Set.empty)) {
      case (result, (line, index)) =>
        for
          dots <- result
          point <- parsePoint(filename, line, index + 1)
        yield dots + point
    }
end parseDots

private def parsePoint(filename: String, line: String, lineNumber: Int): Either[AocError, Point] =
  line.split(",", -1) match
    case Array(xText, yText) =>
      for
        x <- parseCoordinate(filename, xText, lineNumber, "x")
        y <- parseCoordinate(filename, yText, lineNumber, "y")
      yield Point(x, y)
    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNumber: expected 'x,y', found '$line'"))
end parsePoint

private def parseCoordinate(
    filename: String,
    text: String,
    lineNumber: Int,
    axis: String,
): Either[AocError, Int] = text.toIntOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid $axis coordinate '$text'"))
end parseCoordinate

private def parseFolds(filename: String, lines: Seq[String]): Either[AocError, Seq[Fold]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one fold instruction"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Fold]]](Right(Vector.empty)) {
      case (result, (line, index)) =>
        for
          folds <- result
          fold <- parseFold(filename, line, index + 1)
        yield folds :+ fold
    }
end parseFolds

private def parseFold(filename: String, line: String, foldNumber: Int): Either[AocError, Fold] =
  line match
    case s"fold along x=$value" => parseCoordinate(filename, value, foldNumber, "x")
        .map(Fold(Axis.Vertical, _))
    case s"fold along y=$value" => parseCoordinate(filename, value, foldNumber, "y")
        .map(Fold(Axis.Horizontal, _))
    case _ =>
      Left(AocError.ParseError(filename, s"fold $foldNumber: invalid fold instruction '$line'"))
end parseFold
