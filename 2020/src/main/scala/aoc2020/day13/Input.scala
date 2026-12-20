package aoc2020.day13

import aoc2020.util.AocError

/** The earliest departure timestamp and the scheduled in-service buses from the shuttle notes. */
final case class Input(earliestDeparture: Long, buses: Seq[ScheduledBus])

/** Parse the two-line notes: an earliest timestamp followed by comma-separated bus IDs or `x`. */
def parse(filename: String, input: String): Either[AocError, Input] =
  input.linesIterator.toSeq match
    case Seq(timestampLine, busesLine) =>
      for
        timestamp <- parseTimestamp(filename, timestampLine)
        buses <- parseBuses(filename, busesLine)
      yield Input(timestamp, buses)
    case lines => Left(
        AocError
          .ParseError(filename, s"expected 2 lines (timestamp and bus list), got ${lines.size}")
      )
end parse

private def parseTimestamp(filename: String, line: String): Either[AocError, Long] =
  val trimmed = line.trim
  if trimmed.isEmpty || !trimmed.forall(isAsciiDigit) then
    Left(
      AocError.ParseError(filename, s"line 1: expected a non-negative timestamp, got \"$trimmed\"")
    )
  else
    trimmed.toLongOption
      .toRight(AocError.ParseError(filename, s"line 1: timestamp is out of range: \"$trimmed\""))
end parseTimestamp

private def parseBuses(filename: String, line: String): Either[AocError, Seq[ScheduledBus]] =
  val trimmed = line.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "line 2: expected a bus list"))
  else
    trimmed.split(",", -1).zipWithIndex
      .foldLeft[Either[AocError, Seq[ScheduledBus]]](Right(Seq.empty)) {
        case (result, (token, index)) =>
          for
            buses <- result
            parsed <- parseBus(filename, token.trim, index + 1)
          yield parsed.fold(buses)(bus => buses :+ ScheduledBus(bus, index))
      }.flatMap { buses =>
        if buses.isEmpty then
          Left(AocError.ParseError(filename, "line 2: expected at least one bus in service"))
        else Right(buses)
      }
end parseBuses

private def parseBus(
    filename: String,
    token: String,
    position: Int,
): Either[AocError, Option[BusId]] =
  if token == "x" then Right(None)
  else if token.isEmpty || !token.forall(isAsciiDigit) then
    Left(AocError.ParseError(
      filename,
      s"line 2, entry $position: expected a positive bus ID or 'x', got \"$token\"",
    ))
  else
    token.toIntOption match
      case None => Left(
          AocError
            .ParseError(filename, s"line 2, entry $position: bus ID is out of range: \"$token\"")
        )
      case Some(value) if value <= 0 =>
        Left(AocError.ParseError(
          filename,
          s"line 2, entry $position: bus ID must be positive, got \"$token\"",
        ))
      case Some(value) => Right(Some(BusId(value)))
end parseBus

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'
