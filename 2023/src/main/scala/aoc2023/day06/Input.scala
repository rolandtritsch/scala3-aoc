package aoc2023.day06

import aoc2023.util.AocError

/** Parse the Time and Distance sheets into their paired races. */
def parse(filename: String, input: String): Either[AocError, Seq[Race]] =
  input.linesIterator.toSeq match
    case Seq(timeLine, distanceLine) =>
      for
        times <- parseNumbers(filename, "Time:", timeLine)
        distances <- parseNumbers(filename, "Distance:", distanceLine)
        races <- pairRaces(filename, times, distances)
      yield races
    case _ => Left(AocError.ParseError(filename, "expected exactly two lines: Time and Distance"))
end parse

/** Parse the numbers following a sheet label on one line. */
private def parseNumbers(
    filename: String,
    label: String,
    line: String,
): Either[AocError, Seq[Long]] =
  val trimmed = line.trim
  if !trimmed.startsWith(label) then
    Left(AocError.ParseError(filename, s"expected a line starting with '$label'"))
  else
    val tokens = trimmed.drop(label.length).trim.split("\\s+").toSeq.filter(_.nonEmpty)
    if tokens.isEmpty then
      Left(AocError.ParseError(filename, s"$label expected at least one number"))
    else
      tokens.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) { (acc, token) =>
        for
          values <- acc
          value <- token.toLongOption match
            case Some(number) if number >= 0 => Right(number)
            case _ => Left(AocError.ParseError(filename, s"$label has an invalid number: $token"))
        yield values :+ value
      }
end parseNumbers

/** Pair the time and distance columns into races, rejecting mismatched counts and zero times. */
private def pairRaces(
    filename: String,
    times: Seq[Long],
    distances: Seq[Long],
): Either[AocError, Seq[Race]] =
  if times.length != distances.length then
    Left(AocError.ParseError(
      filename,
      s"time and distance counts differ: ${times.length} vs ${distances.length}",
    ))
  else if times.contains(0L) then
    Left(AocError.ParseError(filename, "every race time must be positive"))
  else Right(times.zip(distances).map((time, distance) => Race(time, distance)))
end pairRaces
