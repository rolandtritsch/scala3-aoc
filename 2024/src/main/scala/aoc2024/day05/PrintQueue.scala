package aoc2024.day05

import aoc2024.util.AocError

/** Validated printer input: the ordering rules followed by the updates to check. */
final case class PrintQueue(rules: Seq[OrderRule], updates: Seq[Update])

/** Parse the `X|Y` ordering rules and the comma-separated updates, split by a blank line. */
def parse(filename: String, input: String): Either[AocError, PrintQueue] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected ordering rules and updates"))
  else
    splitSections(filename, lines).flatMap { (ruleLines, updateLines) =>
      for
        rules <- parseRules(filename, ruleLines)
        updates <- parseUpdates(filename, updateLines, ruleLines.length + 2)
      yield PrintQueue(rules, updates)
    }
end parse

/** Split the input at its first blank line into rule lines and update lines. */
private def splitSections(
    filename: String,
    lines: Seq[String],
): Either[AocError, (Seq[String], Seq[String])] =
  val separator = lines.indexWhere(_.isEmpty)
  if separator < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between the rules and the updates"))
  else if separator == 0 then
    Left(AocError.ParseError(filename, "line 1: expected at least one ordering rule"))
  else Right((lines.take(separator), lines.drop(separator + 1)))
end splitSections

/** Parse every `X|Y` ordering rule, keeping them in input order. */
private def parseRules(filename: String, lines: Seq[String]): Either[AocError, Seq[OrderRule]] =
  lines.zipWithIndex.foldLeft[Either[AocError, Seq[OrderRule]]](Right(Vector.empty)) {
    case (acc, (line, index)) => acc
        .flatMap(rules => parseRule(filename, index + 1, line).map(rules :+ _))
  }

/** Parse one `X|Y` rule, requiring exactly two page numbers separated by a pipe. */
private def parseRule(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, OrderRule] = line.split("\\|", -1).toSeq match
  case Seq(earlierText, laterText) =>
    for
      earlier <- parsePage(filename, lineNumber, earlierText)
      later <- parsePage(filename, lineNumber, laterText)
    yield OrderRule(earlier, later)
  case fields => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected two pages separated by '|', found ${fields.length}",
    ))
end parseRule

/** Parse every comma-separated update, keeping them in input order. */
private def parseUpdates(
    filename: String,
    lines: Seq[String],
    firstLineNumber: Int,
): Either[AocError, Seq[Update]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, s"line $firstLineNumber: expected at least one update"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Update]]](Right(Vector.empty)) {
      case (acc, (line, index)) => acc.flatMap(updates =>
          parseUpdate(filename, firstLineNumber + index, line).map(updates :+ _)
        )
    }
end parseUpdates

/** Parse one update's page list, validating its page count and distinct pages. */
private def parseUpdate(filename: String, lineNumber: Int, line: String): Either[AocError, Update] =
  parsePages(filename, lineNumber, line.split(",", -1).toSeq)
    .flatMap(pages => validateUpdate(filename, lineNumber, pages)).map(Update.apply)

/** Parse every comma-separated field of an update as a page number. */
private def parsePages(
    filename: String,
    lineNumber: Int,
    texts: Seq[String],
): Either[AocError, Seq[Page]] = texts.foldLeft[Either[AocError, Seq[Page]]](Right(Vector.empty)) {
  (acc, text) => acc.flatMap(pages => parsePage(filename, lineNumber, text).map(pages :+ _))
}
end parsePages

/** Require an odd page count (so a middle page exists) with no repeated pages. */
private def validateUpdate(
    filename: String,
    lineNumber: Int,
    pages: Seq[Page],
): Either[AocError, Seq[Page]] =
  if pages.length % 2 == 0 then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected an odd number of pages, found ${pages.length}",
    ))
  else if pages.distinct.length != pages.length then
    Left(AocError.ParseError(filename, s"line $lineNumber: duplicate page numbers"))
  else Right(pages)
end validateUpdate
