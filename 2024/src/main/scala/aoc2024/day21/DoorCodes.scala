package aoc2024.day21

import aoc2024.util.AocError

/** The validated door codes from the Day21 input, in problem order. */
final case class DoorCodes(codes: Seq[DoorCode])

/** Parse one code per line, requiring digits before a trailing activating `A`. */
def parse(filename: String, input: String): Either[AocError, DoorCodes] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one door code"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[DoorCode]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(codes => parseLine(filename, index + 1, line).map(codes :+ _))
    }.map(DoorCodes.apply)
end parse

/** Parse one code line into its button sequence. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, DoorCode] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a door code"))
  else if !line.endsWith("A") then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a trailing 'A'"))
  else
    parseDigits(filename, lineNumber, line)
      .map(buttons => DoorCode(buttons :+ NumericButton.Activate))
end parseLine

/** Parse the digits before a code's trailing `A` into numeric buttons. */
private def parseDigits(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Seq[NumericButton]] =
  val digits = line.dropRight(1)
  if digits.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a digit before 'A'"))
  else
    digits.zipWithIndex.foldLeft[Either[AocError, Seq[NumericButton]]](Right(Seq.empty)) {
      case (acc, (char, index)) => acc
          .flatMap(buttons => parseDigit(filename, lineNumber, index + 1, char).map(buttons :+ _))
    }
end parseDigits

/** Parse one digit character, reporting its line and column when invalid. */
private def parseDigit(
    filename: String,
    lineNumber: Int,
    column: Int,
    char: Char,
): Either[AocError, NumericButton] = digitOf(char) match
  case Some(digit) => Right(NumericButton.Digit(digit))
  case None        => Left(
      AocError.ParseError(filename, s"line $lineNumber: invalid digit '$char' at column $column")
    )
end parseDigit
