package aoc2023.day08

import aoc2023.util.AocError

/** Parse the cyclic instructions and complete route table from raw input. */
def parse(filename: String, input: String): Either[AocError, Wasteland] =
  val lines = input.linesIterator.toSeq
  lines.headOption match
    case None => Left(AocError.ParseError(filename, "expected an instruction line"))
    case Some(instructionLine) =>
      for
        instructions <- parseInstructions(filename, instructionLine)
        parsedRoutes <- parseRoutes(filename, lines.drop(1))
        routes <- validateTargets(filename, parsedRoutes)
      yield Wasteland(instructions, routes)
end parse

/** Translate every instruction character, reporting the first invalid column. */
private def parseInstructions(filename: String, line: String): Either[AocError, Seq[Direction]] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, "line 1: instruction line must not be empty"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, Seq[Direction]]](Right(Seq.empty)) {
      case (acc, (char, column)) =>
        for
          directions <- acc
          direction <- parseDirection(char).toRight(
            AocError
              .ParseError(filename, s"line 1, column ${column + 1}: invalid instruction '$char'")
          )
        yield directions :+ direction
    }
end parseInstructions

/** Parse every non-blank route line, rejecting duplicate node definitions. */
private def parseRoutes(filename: String, lines: Seq[String]): Either[AocError, Map[Node, Route]] =
  lines.zipWithIndex
    .foldLeft[Either[AocError, Map[Node, Route]]](Right(Map.empty)) { case (acc, (raw, index)) =>
      val lineNumber = index + 2
      val line = raw.trim
      if line.isEmpty then acc
      else
        for
          routes <- acc
          parsed <- parseRoute(filename, line, lineNumber)
          (node, route) = parsed
          _ <-
            if routes.contains(node) then
              Left(
                AocError
                  .ParseError(filename, s"line $lineNumber: duplicate route for ${nodeLabel(node)}")
              )
            else Right(())
        yield routes.updated(node, route)
    }
end parseRoutes

/** Parse one `AAA = (BBB, CCC)` route line with exact separators. */
private def parseRoute(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, (Node, Route)] =
  if hasRouteSyntax(line) then
    for
      node <- parseNode(filename, line.slice(0, 3), lineNumber)
      left <- parseNode(filename, line.slice(7, 10), lineNumber)
      right <- parseNode(filename, line.slice(12, 15), lineNumber)
    yield (node, Route(left, right))
  else Left(AocError.ParseError(filename, s"line $lineNumber: expected 'AAA = (BBB, CCC)': $line"))
end parseRoute

/** True when a line has the fixed separators of a route definition. */
private def hasRouteSyntax(line: String): Boolean = line.length == 16 && line.charAt(3) == ' ' &&
  line.charAt(4) == '=' && line.charAt(5) == ' ' && line.charAt(6) == '(' &&
  line.charAt(10) == ',' && line.charAt(11) == ' ' && line.charAt(15) == ')'

/** Reject any route that points at a node with no route definition. */
private def validateTargets(
    filename: String,
    routes: Map[Node, Route],
): Either[AocError, Map[Node, Route]] =
  val ordered = routes.toSeq.sortBy { case (node, _) => nodeLabel(node) }
  ordered.collectFirst {
    case (node, Route(left, _)) if !routes.contains(left) =>
      s"${nodeLabel(node)} references undefined node ${nodeLabel(left)}"
    case (node, Route(_, right)) if !routes.contains(right) =>
      s"${nodeLabel(node)} references undefined node ${nodeLabel(right)}"
  } match
    case Some(message) => Left(AocError.ParseError(filename, message))
    case None          => Right(routes)
end validateTargets
