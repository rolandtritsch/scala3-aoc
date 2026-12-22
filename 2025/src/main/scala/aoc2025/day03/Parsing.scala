package aoc2025.day03

import aoc2025.util.AocError

/** Parse one battery bank per non-blank line, each a sequence of digits 1..9. */
def parse(filename: String, input: String): Either[AocError, Seq[BatteryBank]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one battery bank"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[BatteryBank]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(banks => parseBank(filename, index + 1, line).map(banks :+ _))
    }
end parse

/** Parse one line into a bank, requiring at least twelve batteries so part 2 can pick twelve. */
private def parseBank(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, BatteryBank] =
  val text = line.trim
  parseDigits(filename, lineNumber, text).flatMap { joltages =>
    if joltages.length < 12 then
      Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected at least twelve batteries in '$text'")
      )
    else Right(BatteryBank(joltages))
  }
end parseBank

/** Translate every character of the line into a validated joltage. */
private def parseDigits(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Seq[Joltage]] =
  val parsed = text.toSeq.map(digit => (digit, Joltage.fromDigit(digit)))
  parsed.collectFirst { case (digit, None) => digit } match
    case Some(invalid) =>
      Left(AocError.ParseError(filename, s"line $lineNumber: invalid joltage digit '$invalid'"))
    case None => Right(parsed.collect { case (_, Some(joltage)) => joltage })
end parseDigits
