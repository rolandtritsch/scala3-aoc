package aoc2025.day02

import aoc2025.util.AocError

/** Parse comma-separated `start-end` product ID ranges, ignoring layout whitespace. */
def parse(filename: String, input: String): Either[AocError, Seq[IdRange]] =
  val tokens = input.filterNot(_.isWhitespace).split(",").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one product ID range"))
  else
    tokens.zipWithIndex.foldLeft[Either[AocError, Seq[IdRange]]](Right(Seq.empty)) {
      case (acc, (token, index)) => acc
          .flatMap(ranges => parseRange(filename, index + 1, token).map(ranges :+ _))
    }
end parse

/** Parse one `start-end` range and validate that start does not exceed end. */
private def parseRange(
    filename: String,
    rangeNumber: Int,
    token: String,
): Either[AocError, IdRange] = token.split("-", -1).toSeq match
  case Seq(startText, endText) =>
    for
      start <- parseId(filename, rangeNumber, startText)
      end <- parseId(filename, rangeNumber, endText)
      range <-
        if start <= end then Right(IdRange(start, end))
        else
          Left(AocError.ParseError(filename, s"range $rangeNumber: start $start exceeds end $end"))
    yield range
  case _ =>
    Left(AocError.ParseError(filename, s"range $rangeNumber: expected 'start-end' in '$token'"))
end parseRange

/** Parse a non-negative product ID, rejecting leading zeroes and non-digit text. */
private def parseId(filename: String, rangeNumber: Int, text: String): Either[AocError, Long] =
  val validText = text.nonEmpty && text.forall(_.isDigit) &&
    (text.length == 1 || !text.startsWith("0"))
  if validText then
    text.toLongOption
      .toRight(AocError.ParseError(filename, s"range $rangeNumber: invalid product ID '$text'"))
  else Left(AocError.ParseError(filename, s"range $rangeNumber: invalid product ID '$text'"))
end parseId
