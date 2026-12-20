package aoc2020.day07

import aoc2020.util.AocError

private val containMarker: String = " bags contain "
private val noOtherBags: String = "no other bags"

/** Parse every trimmed line as one bag rule, rejecting malformed syntax. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one bag rule"))
  else
    lines.foldLeft[Either[AocError, Seq[BagRule]]](Right(Seq.empty)) {
      case (rules, (rawLine, index)) =>
        for
          parsed <- rules
          rule <- parseRule(filename, rawLine.trim, index + 1)
        yield parsed :+ rule
    }.flatMap { rules =>
      if rules.isEmpty then Left(AocError.ParseError(filename, "expected at least one bag rule"))
      else Right(Input(rules))
    }
end parse

private def parseRule(filename: String, line: String, lineNumber: Int): Either[AocError, BagRule] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else
    val markerIndex = line.indexOf(containMarker)
    if markerIndex <= 0 then
      Left(AocError.ParseError(filename, s"line $lineNumber: expected \" bags contain \""))
    else if !line.endsWith(".") then
      Left(AocError.ParseError(filename, s"line $lineNumber: expected a trailing period"))
    else
      val colorText = line.substring(0, markerIndex)
      val contentsText = line.substring(markerIndex + containMarker.length, line.length - 1).trim
      for
        color <- parseColor(filename, colorText, lineNumber)
        contents <- parseContents(filename, contentsText, lineNumber)
      yield BagRule(color, contents)
end parseRule

private def parseContents(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, Seq[BagCount]] =
  if text == noOtherBags then Right(Seq.empty)
  else if text.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected bag contents"))
  else
    text.split(",", -1).toSeq.map(_.trim)
      .foldLeft[Either[AocError, Seq[BagCount]]](Right(Seq.empty)) { (contents, entry) =>
        for
          parsed <- contents
          count <- parseBagCount(filename, entry, lineNumber)
          _ <-
            if parsed.exists(_.bag == count.bag) then
              Left(AocError.ParseError(
                filename,
                s"line $lineNumber: duplicate bag \"${bagColorValue(count.bag)}\"",
              ))
            else Right(())
        yield parsed :+ count
      }
end parseContents

private def parseBagCount(
    filename: String,
    entry: String,
    lineNumber: Int,
): Either[AocError, BagCount] =
  val tokens = entry.split("\\s+").toSeq.filter(_.nonEmpty)
  tokens match
    case countToken +: rest if rest.length >= 2 =>
      val bagWord = rest.last
      val colorTokens = rest.init
      for
        count <- parseCount(filename, countToken, lineNumber)
        bagWordValid <-
          if bagWord == (if count == 1 then "bag" else "bags") then Right(())
          else
            Left(AocError.ParseError(
              filename,
              s"line $lineNumber: expected \"${if count == 1 then "bag" else "bags"}\" after count",
            ))
        color <- parseColor(filename, colorTokens.mkString(" "), lineNumber)
      yield BagCount(color, count)
    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNumber: malformed bag count \"$entry\""))
end parseBagCount

private def parseCount(filename: String, text: String, lineNumber: Int): Either[AocError, Int] =
  if text.nonEmpty && text.forall(isAsciiDigit) then
    text.toIntOption.toRight(
      AocError.ParseError(filename, s"line $lineNumber: bag count is out of range: \"$text\"")
    ).flatMap { count =>
      if count > 0 then Right(count)
      else Left(AocError.ParseError(filename, s"line $lineNumber: bag count must be positive"))
    }
  else
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected a positive bag count, got \"$text\"")
    )
end parseCount

private def parseColor(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, BagColor] =
  val tokens = text.trim.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a bag color"))
  else if tokens.exists(token => !token.forall(isLowerAscii)) then
    Left(AocError.ParseError(filename, s"line $lineNumber: malformed bag color \"$text\""))
  else Right(bagColor(tokens.mkString(" ")))
end parseColor

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'

private def isLowerAscii(symbol: Char): Boolean = symbol >= 'a' && symbol <= 'z'
