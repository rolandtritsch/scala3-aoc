package aoc2021.day12

import aoc2021.util.AocError

/** The validated cave system: undirected connections plus the start and end caves. */
final case class Input(connections: Map[Cave, Seq[Cave]], start: Cave, end: Cave)
end Input

/** Parse every line as `cave-cave` and build the undirected cave graph. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one cave connection"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[(Cave, Cave)]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          edges <- result
          edge <- parseConnection(filename, line, index + 1)
        yield edges :+ edge
    }.flatMap(edges => buildInput(filename, edges))
end parse

private def parseConnection(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, (Cave, Cave)] = line.split("-", -1) match
  case Array(fromText, toText) =>
    for
      from <- parseCave(filename, fromText, lineNumber)
      to <- parseCave(filename, toText, lineNumber)
      edge <-
        if from == to then
          Left(
            AocError
              .ParseError(filename, s"line $lineNumber: cave '$fromText' cannot connect to itself")
          )
        else Right((from, to))
    yield edge
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'cave-cave'"))
end parseConnection

private def parseCave(filename: String, text: String, lineNumber: Int): Either[AocError, Cave] =
  if text.nonEmpty && text.forall(c => c >= 'a' && c <= 'z') then
    Right(Cave(caveName(text), CaveKind.Small))
  else if text.nonEmpty && text.forall(c => c >= 'A' && c <= 'Z') then
    Right(Cave(caveName(text), CaveKind.Big))
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: cave name '$text' must be all lowercase or all uppercase letters",
    ))
end parseCave

private def buildInput(filename: String, edges: Seq[(Cave, Cave)]): Either[AocError, Input] =
  val connections = edges.foldLeft(Map.empty[Cave, Seq[Cave]]) { case (acc, (from, to)) =>
    acc.updated(from, (acc.getOrElse(from, Seq.empty) :+ to).distinct)
      .updated(to, (acc.getOrElse(to, Seq.empty) :+ from).distinct)
  }
  val start = Cave(caveName("start"), CaveKind.Small)
  val end = Cave(caveName("end"), CaveKind.Small)
  if !connections.contains(start) then Left(AocError.ParseError(filename, "missing 'start' cave"))
  else if !connections.contains(end) then Left(AocError.ParseError(filename, "missing 'end' cave"))
  else Right(Input(connections, start, end))
end buildInput
