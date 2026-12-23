package aoc2026.day07

import aoc2026.util.AocError

/** Parse the location instructions, ignoring blank lines. */
def parse(filename: String, input: String): Either[AocError, Puzzle] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  lines.foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) {
    case (acc, (line, lineNumber)) => acc
        .flatMap(instructions => parseLine(filename, line, lineNumber).map(instructions :+ _))
  }.flatMap { instructions =>
    if instructions.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one instruction"))
    else Right(Puzzle(instructions))
  }
end parse

/** Parse one non-blank instruction line. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] = line.split("\\s+").toSeq match
  case Seq(location, "is", "at", position) =>
    for
      name <- parseLocationName(filename, lineNumber, location)
      parsed <- parsePosition(filename, lineNumber, position)
    yield Instruction.At(name, parsed)
  case Seq(location, "is", offset, "from", origin) =>
    for
      name <- parseLocationName(filename, lineNumber, location)
      delta <- parseOffset(filename, lineNumber, offset)
      from <- parseLocationName(filename, lineNumber, origin)
    yield Instruction.OffsetFrom(name, delta, from)
  case Seq(location, "is", "between", first, "and", second) =>
    for
      name <- parseLocationName(filename, lineNumber, location)
      a <- parseLocationName(filename, lineNumber, first)
      b <- parseLocationName(filename, lineNumber, second)
    yield Instruction.Between(name, a, b)
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: unexpected instruction '$line'"))
end parseLine

/** Parse an `x,y` position token. */
private def parsePosition(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Position] = parsePair(filename, lineNumber, token).map((x, y) => Position(x, y))

/** Parse a `dx,dy` offset token. */
private def parseOffset(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Offset] = parsePair(filename, lineNumber, token).map((x, y) => Offset(x, y))

/** Parse two comma-separated signed integers. */
private def parsePair(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, (Int, Int)] = token.split(",", -1).toSeq match
  case Seq(x, y) =>
    for
      parsedX <- parseSignedInt(filename, lineNumber, x)
      parsedY <- parseSignedInt(filename, lineNumber, y)
    yield (parsedX, parsedY)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected x,y coordinates, got '$token'"))
end parsePair

/** Parse a decimal integer with an optional leading sign. */
private def parseSignedInt(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] =
  val unsigned = if token.startsWith("+") || token.startsWith("-") then token.drop(1) else token
  if unsigned.nonEmpty && unsigned.forall(_.isDigit) then
    token.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
end parseSignedInt
