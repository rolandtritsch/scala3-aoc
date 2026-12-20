package aoc2020.day16

import aoc2020.util.AocError

/** All validated information read from the Day16 ticket notes. */
final case class Input(fields: Seq[TicketField], yourTicket: Ticket, nearbyTickets: Seq[Ticket])

/** Parse the rules, your ticket, and nearby tickets into validated domain values. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val numbered = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1)).toSeq
  splitSections(numbered) match
    case Seq(rulesSection, yourTicketSection, nearbySection) =>
      parseSections(filename, rulesSection, yourTicketSection, nearbySection)
    case sections => Left(AocError.ParseError(
        filename,
        s"expected 3 sections (rules, your ticket, nearby tickets), got ${sections.size}",
      ))
end parse

private def parseSections(
    filename: String,
    rulesSection: Seq[(String, Int)],
    yourTicketSection: Seq[(String, Int)],
    nearbySection: Seq[(String, Int)],
): Either[AocError, Input] =
  for
    fields <- parseRules(filename, rulesSection)
    _ <- validateUniqueFieldNames(filename, fields)
    yourTicket <- parseYourTicket(filename, yourTicketSection)
    nearbyTickets <- parseNearbyTickets(filename, nearbySection)
    _ <- validateTicketWidths(filename, fields, yourTicket, nearbyTickets)
  yield Input(fields, yourTicket, nearbyTickets)
end parseSections

/** Group trimmed, line-numbered lines into blank-line-separated sections. */
private def splitSections(lines: Seq[(String, Int)]): Seq[Seq[(String, Int)]] = lines
  .foldLeft(List.empty[List[(String, Int)]]) { (sections, numbered) =>
    if numbered._1.isEmpty then
      sections match
        case Nil       => Nil
        case head :: _ => if head.isEmpty then sections else Nil :: sections
    else
      sections match
        case Nil          => List(List(numbered))
        case head :: tail => (numbered :: head) :: tail
  }.reverse.map(_.reverse).filter(_.nonEmpty)
end splitSections

private def parseRules(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[TicketField]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one ticket field rule"))
  else parseEach(lines)((line, lineNumber) => parseTicketField(filename, line, lineNumber))
end parseRules

private def parseEach[A](
    lines: Seq[(String, Int)]
)(parseLine: (String, Int) => Either[AocError, A]): Either[AocError, Seq[A]] = lines
  .foldLeft[Either[AocError, Seq[A]]](Right(Seq.empty)) { case (result, (line, lineNumber)) =>
    for
      values <- result
      value <- parseLine(line, lineNumber)
    yield values :+ value
  }
end parseEach

private def parseTicketField(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, TicketField] =
  val colonIndex = line.indexOf(':')
  if colonIndex < 0 then
    Left(AocError.ParseError(filename, s"line $lineNumber: missing ':' in field rule \"$line\""))
  else
    val name = line.substring(0, colonIndex).trim
    val rangesText = line.substring(colonIndex + 1).trim
    if name.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: empty field name in \"$line\""))
    else parseRanges(filename, rangesText, lineNumber).map(ranges => TicketField(name, ranges))
end parseTicketField

private def parseRanges(
    filename: String,
    rangesText: String,
    lineNumber: Int,
): Either[AocError, Seq[InclusiveRange]] =
  val parts = rangesText.split("\\s+or\\s+", -1).map(_.trim).toSeq
  if rangesText.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: missing ranges"))
  else if parts.exists(_.isEmpty) then
    Left(AocError.ParseError(filename, s"line $lineNumber: malformed ranges \"$rangesText\""))
  else
    parseEach(parts.map(part => (part, lineNumber))) { (part, number) =>
      parseRange(filename, part, number)
    }
end parseRanges

private def parseRange(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, InclusiveRange] = text.split("-", -1) match
  case Array(lowText, highText) if isDigits(lowText) && isDigits(highText) =>
    for
      low <- parseInt(filename, lowText, lineNumber)
      high <- parseInt(filename, highText, lineNumber)
      range <-
        if low <= high then Right(InclusiveRange(low, high))
        else
          Left(AocError.ParseError(
            filename,
            s"line $lineNumber: range lower bound exceeds upper bound in \"$text\"",
          ))
    yield range
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected range like 1-3, got \"$text\""))
end parseRange

private def parseInt(filename: String, text: String, lineNumber: Int): Either[AocError, Int] = text
  .toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: integer is out of range: \"$text\""))

private def isDigits(text: String): Boolean = text.nonEmpty &&
  text.forall(symbol => symbol >= '0' && symbol <= '9')

private def parseYourTicket(filename: String, lines: Seq[(String, Int)]): Either[AocError, Ticket] =
  lines match
    case Seq((header, headerLine), (ticketLine, ticketLineNumber)) =>
      if header != "your ticket:" then
        Left(
          AocError
            .ParseError(filename, s"line $headerLine: expected \"your ticket:\", got \"$header\"")
        )
      else parseTicket(filename, ticketLine, ticketLineNumber)
    case _ => Left(
        AocError.ParseError(filename, "expected a \"your ticket:\" section with exactly one ticket")
      )
end parseYourTicket

private def parseNearbyTickets(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[Ticket]] = lines match
  case (header, headerLine) +: ticketLines =>
    if header != "nearby tickets:" then
      Left(
        AocError
          .ParseError(filename, s"line $headerLine: expected \"nearby tickets:\", got \"$header\"")
      )
    else parseEach(ticketLines)((line, number) => parseTicket(filename, line, number))
  case Nil => Left(AocError.ParseError(filename, "missing \"nearby tickets:\" section"))
end parseNearbyTickets

private def parseTicket(filename: String, line: String, lineNumber: Int): Either[AocError, Ticket] =
  val parts = line.split(",", -1).map(_.trim).toSeq
  if line.isEmpty || parts.exists(_.isEmpty) then
    Left(AocError.ParseError(filename, s"line $lineNumber: malformed ticket \"$line\""))
  else if !parts.forall(isDigits) then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: ticket contains a non-numeric value: \"$line\"")
    )
  else
    parseEach(parts.map(part => (part, lineNumber))) { (part, number) =>
      parseInt(filename, part, number)
    }.map(values => Ticket(values))
end parseTicket

private def validateUniqueFieldNames(
    filename: String,
    fields: Seq[TicketField],
): Either[AocError, Unit] =
  fields.groupBy(_.name).collectFirst { case (name, copies) if copies.size > 1 => name } match
    case Some(name) => Left(AocError.ParseError(filename, s"duplicate field name \"$name\""))
    case None       => Right(())
end validateUniqueFieldNames

private def validateTicketWidths(
    filename: String,
    fields: Seq[TicketField],
    yourTicket: Ticket,
    nearbyTickets: Seq[Ticket],
): Either[AocError, Unit] =
  val expected = fields.size
  if yourTicket.values.size != expected then
    Left(AocError.ParseError(
      filename,
      s"your ticket has ${yourTicket.values.size} values but $expected fields are declared",
    ))
  else
    nearbyTickets.zipWithIndex.collectFirst {
      case (ticket, index) if ticket.values.size != expected => index + 1
    } match
      case Some(nearbyIndex) => Left(AocError.ParseError(
          filename,
          s"nearby ticket $nearbyIndex has the wrong number of values (expected $expected)",
        ))
      case None => Right(())
end validateTicketWidths
