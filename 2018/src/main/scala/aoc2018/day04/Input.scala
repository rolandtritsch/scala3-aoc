package aoc2018.day04

import aoc2018.util.AocError

/** The observations made at the guard post, one record per line. */
final case class Input(records: Seq[Record])

/** Parse every observation line into a validated `Record`. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one observation record"))
  else
    lines.foldLeft[Either[AocError, Seq[Record]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      for
        records <- acc
        record <- parseRecord(filename, line, index + 1)
      yield records :+ record
    }.map(Input.apply)
end parse

private def parseRecord(filename: String, line: String, lineNumber: Int): Either[AocError, Record] =
  val closeBracket = line.indexOf(']')
  if !line.startsWith("[") || closeBracket < 1 then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected `[timestamp] message`: $line"))
  else
    for
      timestamp <- parseDateTime(filename, line.substring(1, closeBracket), lineNumber)
      event <- parseEvent(filename, line.substring(closeBracket + 1).trim, lineNumber)
    yield Record(timestamp, event)
end parseRecord

private def parseDateTime(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, DateTime] =
  text.split("[- :]").toSeq.map(_.toIntOption).collect { case Some(value) => value } match
    case Seq(year, month, day, hour, minute) => Right(DateTime(year, month, day, hour, minute))
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: malformed timestamp: $text"))
end parseDateTime

private def parseEvent(
    filename: String,
    message: String,
    lineNumber: Int,
): Either[AocError, Event] = message match
  case "falls asleep" => Right(Event.FallAsleep)
  case "wakes up"     => Right(Event.WakeUp)
  case begin if begin.startsWith("Guard #") && begin.endsWith(" begins shift") =>
    begin.stripPrefix("Guard #").stripSuffix(" begins shift").toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: expected a guard id: $message"))
      .map(Event.BeginShift.apply)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unrecognized guard event: $message"))
end parseEvent
