package aoc2019.day03

import aoc2019.util.AocError

private def parseMove(
    filename: String,
    line: String,
    index: Int,
    token: String,
): Either[AocError, Move] =
  if token.length < 2 then
    Left(AocError.ParseError(filename, s"line $index: too short token: $token"))
  else
    val dir = token.charAt(0) match
      case 'U' => Right(Direction.U)
      case 'D' => Right(Direction.D)
      case 'L' => Right(Direction.L)
      case 'R' => Right(Direction.R)
      case c   =>
        Left(AocError.ParseError(filename, s"line $index: unknown direction '$c' in token $token"))
    val dist = token.substring(1).toIntOption
      .toRight(AocError.ParseError(filename, s"line $index: invalid distance in token $token"))
    for d <- dir; n <- dist yield Move(d, n)
end parseMove

private def parseLine(filename: String, line: String, index: Int): Either[AocError, WirePath] =
  if line.trim.isEmpty then Left(AocError.ParseError(filename, s"line $index: empty line"))
  else
    line.split(",").toSeq.zipWithIndex.foldLeft[Either[AocError, Seq[Move]]](Right(Seq.empty)):
      case (acc, (token, _)) =>
        for moves <- acc; m <- parseMove(filename, line, index, token.trim) yield moves :+ m
    .map(moves => WirePath(moves))
end parseLine

/** Parse the two-line wire input. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.length < 2 then
    Left(AocError.ParseError(filename, s"expected 2 lines, got ${lines.length}"))
  else
    for
      a <- parseLine(filename, lines(0), 1)
      b <- parseLine(filename, lines(1), 2)
    yield Input(a, b)
end parse
