package aoc2020.day02

import aoc2020.util.AocError

/** Parse the password database: one `minimum-maximum letter: password` entry per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one password entry"))
  else
    lines.foldLeft[Either[AocError, Seq[PasswordEntry]]](Right(Seq.empty)) {
      case (entries, (rawLine, index)) =>
        for
          parsed <- entries
          entry <- parseLine(filename, rawLine, index + 1)
        yield parsed :+ entry
    }.map(Input(_))
end parse

private def parseLine(
    filename: String,
    rawLine: String,
    lineNumber: Int,
): Either[AocError, PasswordEntry] =
  val line = rawLine.trim
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a password entry"))
  else
    line.indexOf(':') match
      case -1 => Left(AocError.ParseError(filename, s"line $lineNumber: expected ':' in \"$line\""))
      case colon =>
        val policyText = line.substring(0, colon).trim
        val password = line.substring(colon + 1).trim
        for
          policy <- parsePolicy(filename, policyText, lineNumber)
          validated <- validatePassword(filename, password, lineNumber)
        yield PasswordEntry(policy, validated)
end parseLine

private def parsePolicy(
    filename: String,
    policyText: String,
    lineNumber: Int,
): Either[AocError, Policy] = policyText.split("\\s+").toSeq match
  case Seq(rangeToken, letterToken) =>
    for
      range <- parseCountRange(filename, rangeToken, lineNumber)
      parsedLetter <- parseLetter(filename, letterToken, lineNumber)
    yield Policy(range, parsedLetter)
  case tokens => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected \"minimum-maximum letter\", got \"${tokens.mkString(" ")}\"",
    ))
end parsePolicy

private def parseCountRange(
    filename: String,
    token: String,
    lineNumber: Int,
): Either[AocError, CountRange] = token.split("-", -1).toSeq match
  case Seq(minimumText, maximumText) =>
    for
      minimum <- parseBound(filename, minimumText, "minimum", lineNumber)
      maximum <- parseBound(filename, maximumText, "maximum", lineNumber)
      range <-
        if maximum < minimum then
          Left(
            AocError
              .ParseError(filename, s"line $lineNumber: maximum $maximum is below minimum $minimum")
          )
        else Right(countRange(minimum, maximum))
    yield range
  case _ => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected \"minimum-maximum\", got \"$token\"")
    )
end parseCountRange

private def parseBound(
    filename: String,
    text: String,
    name: String,
    lineNumber: Int,
): Either[AocError, Int] =
  if text.nonEmpty && text.forall(isAsciiDigit) then
    text.toIntOption.toRight(
      AocError.ParseError(filename, s"line $lineNumber: $name count is out of range: \"$text\"")
    )
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: $name count expected a non-negative integer, got \"$text\"",
    ))
end parseBound

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'

private def parseLetter(
    filename: String,
    token: String,
    lineNumber: Int,
): Either[AocError, Letter] =
  if token.length == 1 && token.charAt(0).isLetter then Right(letter(token.charAt(0)))
  else
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected a single letter, got \"$token\"")
    )
end parseLetter

private def validatePassword(
    filename: String,
    password: String,
    lineNumber: Int,
): Either[AocError, String] =
  if password.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a password after ':'"))
  else if password.exists(_.isWhitespace) then
    Left(AocError.ParseError(filename, s"line $lineNumber: unexpected whitespace in password"))
  else Right(password)
end validatePassword
