package aoc2022.day16

import aoc2022.util.AocError

/** The validated tunnel network. */
final case class Input(valves: Map[ValveName, Valve])
end Input

private val valveLine =
  """Valve ([A-Za-z0-9]+) has flow rate=(\d+); tunnels? leads? to valves? (.+)""".r

/** Parse one valve description per line and validate names, tunnels, and the start valve. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one valve"))
  else
    for
      valves <- parseValves(filename, lines)
      _ <- validateTunnels(filename, valves)
      _ <- validateStart(filename, valves)
    yield Input(valves)
end parse

private def parseValves(
    filename: String,
    lines: Seq[String],
): Either[AocError, Map[ValveName, Valve]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Map[ValveName, Valve]]](Right(Map.empty)) {
    case (result, (line, index)) =>
      for
        valves <- result
        valve <- parseLine(filename, line.trim, index + 1)
        _ <- validateUnique(filename, valves, valve.name, index + 1)
      yield valves.updated(valve.name, valve)
  }
end parseValves

private def validateUnique(
    filename: String,
    valves: Map[ValveName, Valve],
    name: ValveName,
    lineNumber: Int,
): Either[AocError, Unit] =
  if valves.contains(name) then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: duplicate valve name '${valveNameValue(name)}'")
    )
  else Right(())
end validateUnique

private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Valve] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: blank line"))
  else
    line match
      case valveLine(rawName, rawFlow, rawTunnels) =>
        for
          name <- parseValveName(filename, lineNumber, rawName)
          flowRate <- rawFlow.toIntOption.toRight(
            AocError.ParseError(filename, s"line $lineNumber: invalid flow rate '$rawFlow'")
          )
          tunnels <- parseTunnels(filename, lineNumber, rawTunnels)
        yield Valve(name, flowRate, tunnels)
      case _ => Left(
          AocError.ParseError(filename, s"line $lineNumber: expected a valve description: '$line'")
        )
end parseLine

private def parseTunnels(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, Seq[ValveName]] =
  val tokens = raw.split(",").toSeq.map(_.trim)
  if tokens.isEmpty || tokens.exists(_.isEmpty) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a tunnel list"))
  else
    tokens.foldLeft[Either[AocError, Seq[ValveName]]](Right(Seq.empty)) { (result, token) =>
      for
        names <- result
        name <- parseValveName(filename, lineNumber, token)
      yield names :+ name
    }
end parseTunnels

private def validateTunnels(
    filename: String,
    valves: Map[ValveName, Valve],
): Either[AocError, Unit] = valves.values.toSeq.foldLeft[Either[AocError, Unit]](Right(())) {
  (result, valve) =>
    result.flatMap { _ =>
      valve.tunnels.find(target => !valves.contains(target)) match
        case Some(missing) => Left(AocError.ParseError(
            filename,
            s"valve '${valveNameValue(valve.name)}' leads to unknown valve '${valveNameValue(
                missing
              )}'",
          ))
        case None => Right(())
    }
}
end validateTunnels

private def validateStart(filename: String, valves: Map[ValveName, Valve]): Either[AocError, Unit] =
  if valves.contains(startValve) then Right(())
  else Left(AocError.ParseError(filename, s"missing start valve '${valveNameValue(startValve)}'"))
