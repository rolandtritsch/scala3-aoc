package aoc2024.day19

import aoc2024.util.AocError

/** Validated Day19 input: available towel patterns and desired designs. */
final case class Onsen(towels: Seq[Towel], designs: Seq[Design])

/** Parse the towel pattern line, a blank separator, then one design per line. */
def parse(filename: String, input: String): Either[AocError, Onsen] =
  val lines = input.linesIterator.toSeq
  lines match
    case Nil => Left(AocError.ParseError(filename, "expected a towel pattern line"))
    case patternLine :: separator :: designLines if separator.isEmpty =>
      for
        towels <- parseTowels(filename, patternLine)
        designs <- designLines.zipWithIndex
          .foldLeft[Either[AocError, Seq[Design]]](Right(Seq.empty)) { case (acc, (line, index)) =>
            acc.flatMap(found => parseDesign(filename, index + 3, line).map(found :+ _))
          }
      yield Onsen(towels, designs)
    case _ :: _ => Left(AocError.ParseError(filename, "line 2: expected a blank line"))
end parse

/** Parse the comma-separated towel patterns on the first line. */
private def parseTowels(filename: String, line: String): Either[AocError, Seq[Towel]] =
  val tokens = line.split(",", -1).toSeq
  tokens.zipWithIndex.foldLeft[Either[AocError, (Seq[Towel], Int)]](Right((Seq.empty, 0))) {
    case (acc, (token, _)) => acc.flatMap { case (towels, columnStart) =>
        val trimmed = token.trim
        if trimmed.isEmpty then
          Left(
            AocError
              .ParseError(filename, s"line 1: empty towel pattern at column ${columnStart + 1}")
          )
        else
          val leadingWhitespace = token.indexWhere(char => !char.isWhitespace)
          parseStripes(filename, 1, trimmed, columnStart + leadingWhitespace)
            .map(stripes => (towels :+ Towel(stripes), columnStart + token.length + 1))
      }
  }.flatMap { case (towels, _) =>
    if towels.isEmpty then
      Left(AocError.ParseError(filename, "line 1: expected at least one towel pattern"))
    else Right(towels)
  }
end parseTowels

/** Parse one design line, rejecting blank lines and invalid stripe characters. */
private def parseDesign(filename: String, lineNumber: Int, line: String): Either[AocError, Design] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty design"))
  else parseStripes(filename, lineNumber, line, 0).map(Design.apply)

/** Parse stripe characters, reporting the first invalid character with its line column. */
private def parseStripes(
    filename: String,
    lineNumber: Int,
    text: String,
    columnOffset: Int,
): Either[AocError, Seq[Stripe]] =
  val invalidIndex = text.indexWhere(char => stripeOf(char).isEmpty)
  if invalidIndex >= 0 then
    val bad = text.charAt(invalidIndex)
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: invalid stripe '$bad' at column ${columnOffset + invalidIndex + 1}",
    ))
  else
    text.toSeq.foldLeft[Either[AocError, Seq[Stripe]]](Right(Seq.empty)) { (acc, char) =>
      acc.flatMap { stripes =>
        stripeOf(char) match
          case Some(stripe) => Right(stripe +: stripes)
          case None         =>
            Left(AocError.ParseError(filename, s"line $lineNumber: invalid stripe '$char'"))
      }
    }.map(_.reverse)
end parseStripes

/** Map one stripe character to its domain value. */
private def stripeOf(char: Char): Option[Stripe] = PartialFunction.condOpt(char) {
  case 'w' => Stripe.White
  case 'u' => Stripe.Blue
  case 'b' => Stripe.Black
  case 'r' => Stripe.Red
  case 'g' => Stripe.Green
}
end stripeOf
