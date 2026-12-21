package aoc2023.day04

import aoc2023.util.AocError

/** Parse every scratchcard, validating sequential numbering and both number lists. */
def parse(filename: String, input: String): Either[AocError, Seq[Card]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one scratchcard"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Card]]](Right(Seq.empty)) { (acc, entry) =>
      val (line, index) = entry
      for
        cards <- acc
        card <- parseLine(filename, line, index + 1)
      yield cards :+ card
    }
end parse

/** Parse one `Card N: winning | owned` line and validate its card number. */
private def parseLine(filename: String, line: String, expectedId: Int): Either[AocError, Card] =
  val colonIndex = line.indexOf(':')
  if colonIndex < 0 then Left(AocError.ParseError(filename, s"card $expectedId is missing ':'"))
  else
    val header = line.substring(0, colonIndex).trim
    val rest = line.substring(colonIndex + 1)
    val barParts = rest.split("\\|", -1)
    if barParts.length != 2 then
      Left(AocError.ParseError(filename, s"card $expectedId must contain exactly one '|'"))
    else
      for
        id <- parseCardId(filename, header, expectedId)
        winning <- parseNumbers(filename, id, "winning", barParts(0))
        owned <- parseNumbers(filename, id, "owned", barParts(1))
      yield Card(id, winning, owned)
end parseLine

/** Parse the `Card N` header, requiring the expected sequential card number. */
private def parseCardId(filename: String, header: String, expectedId: Int): Either[AocError, Int] =
  header.split("\\s+").toSeq match
    case Seq("Card", number) => number.toIntOption match
        case Some(id) if id == expectedId => Right(id)
        case Some(id)                     =>
          Left(AocError.ParseError(filename, s"expected Card $expectedId, found Card $id"))
        case None => Left(AocError.ParseError(filename, s"invalid card number: $number"))
    case _ => Left(AocError.ParseError(filename, s"invalid card header: $header"))
end parseCardId

/** Parse a whitespace-separated list of non-negative numbers on one side of the bar. */
private def parseNumbers(
    filename: String,
    cardId: Int,
    label: String,
    text: String,
): Either[AocError, Seq[Int]] =
  val tokens = text.trim.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then Left(AocError.ParseError(filename, s"card $cardId has no $label numbers"))
  else
    tokens.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { (acc, token) =>
      for
        values <- acc
        value <- token.toIntOption match
          case Some(number) if number >= 0 => Right(number)
          case _                           =>
            Left(AocError.ParseError(filename, s"card $cardId has invalid $label number: $token"))
      yield values :+ value
    }
end parseNumbers
