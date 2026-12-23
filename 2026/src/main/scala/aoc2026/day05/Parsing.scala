package aoc2026.day05

import aoc2026.util.AocError

/** Parse the whitespace-separated microwave buttons from the puzzle input. */
def parse(filename: String, input: String): Either[AocError, Seq[Button]] =
  val tokens = input.split("\\s+").filter(_.nonEmpty).toSeq
  if tokens.isEmpty then Left(AocError.ParseError(filename, "expected at least one button"))
  else
    tokens.foldLeft[Either[AocError, Vector[Button]]](Right(Vector.empty)) { case (acc, token) =>
      acc.flatMap(buttons => parseButton(filename, token).map(buttons :+ _))
    }
end parse

/** Parse one bracketed button token such as `[*9]` or `[1->9]`. */
private def parseButton(filename: String, token: String): Either[AocError, Button] =
  if token.length < 2 || !token.startsWith("[") || !token.endsWith("]") then
    Left(AocError.ParseError(filename, s"expected a [button] token: $token"))
  else parseLabel(filename, token.slice(1, token.length - 1), token)

/** Parse the label inside a button's brackets. */
private def parseLabel(filename: String, label: String, token: String): Either[AocError, Button] =
  label match
    case "oct"                      => Right(Button.Octal)
    case "bksp"                     => Right(Button.Backspace)
    case _ if label.startsWith("*") =>
      parseNumber(filename, label.drop(1), token).map(Button.Multiply.apply)
    case _ if label.startsWith("/") => parseDivide(filename, label.drop(1), token)
    case _ if label.contains("->")  => parseReplace(filename, label, token)
    case _ if isDigits(label)       => Right(Button.Append(label))
    case _ => Left(AocError.ParseError(filename, s"unrecognized button: $token"))
end parseLabel

/** Parse a division button, rejecting a zero divisor. */
private def parseDivide(
    filename: String,
    divisorText: String,
    token: String,
): Either[AocError, Button] = parseNumber(filename, divisorText, token).flatMap { divisor =>
  if divisor > 0L then Right(Button.Divide(divisor))
  else Left(AocError.ParseError(filename, s"divisor must be positive: $token"))
}
end parseDivide

/** Parse a replacement button's two digit strings. */
private def parseReplace(filename: String, label: String, token: String): Either[AocError, Button] =
  label.split("->", -1).toSeq match
    case Seq(from, to) if isDigits(from) && isDigits(to) => Right(Button.Replace(from, to))
    case _ => Left(AocError.ParseError(filename, s"expected [A->B] with digit strings: $token"))

/** Whether the text is a non-empty sequence of decimal digits. */
private def isDigits(text: String): Boolean = text.nonEmpty && text.forall(_.isDigit)

/** Parse a non-empty digit string as a non-negative Long. */
private def parseNumber(filename: String, digits: String, token: String): Either[AocError, Long] =
  if isDigits(digits) then
    digits.toLongOption
      .toRight(AocError.ParseError(filename, s"expected a number in button: $token"))
  else Left(AocError.ParseError(filename, s"expected a number in button: $token"))
