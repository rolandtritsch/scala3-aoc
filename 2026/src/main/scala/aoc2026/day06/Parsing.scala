package aoc2026.day06

import aoc2026.util.AocError

/** Parse the instruction manual, ignoring blank lines.
  *
  * Each line lists one light and the lights it is wired to; a wire mentioned from either end joins
  * the same two lights.
  */
def parse(filename: String, input: String): Either[AocError, Wiring] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  lines.foldLeft[Either[AocError, Seq[Connection]]](Right(Seq.empty)) {
    case (acc, (line, lineNumber)) => acc
        .flatMap(connections => parseLine(filename, line, lineNumber).map(connections ++ _))
  }.flatMap { connections =>
    if connections.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one connection"))
    else Right(Wiring(connections))
  }
end parse

/** Parse one `light-neighbour,...` connection line. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Seq[Connection]] = line.split("-", -1).toSeq match
  case Seq(light, neighbours) =>
    for
      first <- parseLightId(filename, lineNumber, light)
      rest <- parseNeighbours(filename, lineNumber, neighbours)
    yield rest.map(neighbour => Connection(first, neighbour))
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected light-neighbours, got '$line'"))
end parseLine

/** Parse the comma-separated list of lights wired to one light. */
private def parseNeighbours(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Seq[LightId]] =
  if token.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one neighbour"))
  else
    token.split(",", -1).toSeq.foldLeft[Either[AocError, Seq[LightId]]](Right(Vector.empty)) {
      case (acc, part) => acc.flatMap(ids => parseLightId(filename, lineNumber, part).map(ids :+ _))
    }
end parseNeighbours

/** Parse a light's non-negative integer ID token. */
private def parseLightId(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, LightId] =
  if token.nonEmpty && token.forall(_.isDigit) then
    token.toIntOption.map(lightId)
      .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid light ID '$token'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid light ID '$token'"))
end parseLightId
