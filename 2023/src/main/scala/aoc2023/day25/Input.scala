package aoc2023.day25

import aoc2023.util.AocError

/** Parse and validate the component wiring diagram from raw input. */
def parse(filename: String, input: String): Either[AocError, WiringDiagram] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one component"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, ParseState]](Right(
      ParseState(Vector.empty, Set.empty, Vector.empty, Set.empty)
    )) { case (acc, (line, index)) =>
      for
        state <- acc
        updated <- parseLine(filename, index + 1, line, state)
      yield updated
    }.map(state => WiringDiagram(state.components, state.connections))
end parse

/** Parse one `name: neighbor...` line and merge it into the accumulated diagram. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
    state: ParseState,
): Either[AocError, ParseState] =
  if line.trim.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: blank line"))
  else
    val colonIndex = line.indexOf(':')
    if colonIndex < 0 then
      Left(AocError.ParseError(filename, s"line $lineNumber: expected 'name: neighbors'"))
    else
      val name = line.substring(0, colonIndex).trim
      val neighbors = line.substring(colonIndex + 1).trim.split("\\s+").toVector.filter(_.nonEmpty)
      if name.isEmpty || name.exists(_.isWhitespace) then
        Left(AocError.ParseError(filename, s"line $lineNumber: invalid component name '$name'"))
      else if neighbors.isEmpty then
        Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one neighbor"))
      else if neighbors.contains(name) then
        Left(AocError.ParseError(filename, s"line $lineNumber: self connection on '$name'"))
      else
        neighbors.foldLeft[Either[AocError, ParseState]](Right(state)) { (acc, neighbor) =>
          for
            current <- acc
            updated <- addConnection(filename, lineNumber, name, neighbor, current)
          yield updated
        }
end parseLine

/** Add one undirected connection, rejecting duplicate wires. */
private def addConnection(
    filename: String,
    lineNumber: Int,
    name: String,
    neighbor: String,
    state: ParseState,
): Either[AocError, ParseState] =
  val key = if name <= neighbor then (name, neighbor) else (neighbor, name)
  if state.connectionKeys.contains(key) then
    Left(AocError.ParseError(filename, s"line $lineNumber: duplicate connection $name-$neighbor"))
  else
    val withBoth = addComponent(neighbor, addComponent(name, state))
    Right(withBoth.copy(
      connections = withBoth.connections :+ Connection(key._1, key._2),
      connectionKeys = withBoth.connectionKeys + key,
    ))
end addConnection

/** Register a component name on first appearance, preserving input order. */
private def addComponent(name: String, state: ParseState): ParseState =
  if state.known(name) then state
  else state.copy(components = state.components :+ name, known = state.known + name)
