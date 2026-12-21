package aoc2023.day07

import aoc2023.util.AocError

/** Parse every hand and its bid from the raw input. */
def parse(filename: String, input: String): Either[AocError, Seq[HandBid]] =
  val parsed = input.linesIterator.zipWithIndex
    .foldLeft[Either[AocError, Seq[HandBid]]](Right(Seq.empty)) { case (acc, (raw, index)) =>
      val lineNumber = index + 1
      val line = raw.trim
      if line.isEmpty then acc
      else
        for
          handBids <- acc
          handBid <- parseLine(filename, line, lineNumber)
        yield handBids :+ handBid
    }
  parsed.flatMap { handBids =>
    if handBids.isEmpty then Left(AocError.ParseError(filename, "expected at least one hand"))
    else Right(handBids)
  }
end parse

/** Parse one `HHHHH bid` line. */
private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, HandBid] =
  line.split("\\s+").toSeq match
    case Seq(handToken, bidToken) =>
      for
        hand <- parseHand(filename, handToken, lineNumber)
        bid <- parseBid(filename, bidToken, lineNumber)
      yield HandBid(hand, bid)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'hand bid': $line"))
end parseLine

/** Parse a five-card hand token. */
private def parseHand(filename: String, raw: String, lineNumber: Int): Either[AocError, Hand] =
  if raw.length != 5 then
    Left(AocError.ParseError(filename, s"line $lineNumber: a hand must have five cards: $raw"))
  else
    raw.zipWithIndex.foldLeft[Either[AocError, Seq[Card]]](Right(Seq.empty)) {
      case (acc, (char, column)) =>
        for
          cards <- acc
          card <- parseCard(char).toRight(
            AocError
              .ParseError(filename, s"line $lineNumber, column ${column + 1}: invalid card '$char'")
          )
        yield cards :+ card
    }.flatMap(cards =>
      makeHand(cards).toRight(
        AocError.ParseError(filename, s"line $lineNumber: a hand must have five cards: $raw")
      )
    )
end parseHand

/** Parse a non-negative bid amount. */
private def parseBid(filename: String, raw: String, lineNumber: Int): Either[AocError, Long] =
  raw.toLongOption match
    case Some(bid) if bid >= 0 => Right(bid)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: invalid bid: $raw"))
