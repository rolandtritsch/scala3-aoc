package aoc2024.day07

import aoc2024.util.AocError

/** One validated calibration equation: a target test value and its operands in input order. */
final case class CalibrationEquation(testValue: Long, operands: Seq[Long])

/** Parse one equation per non-blank line, each written as `<test value>: <operand> <operand> ...`.
  */
def parse(filename: String, input: String): Either[AocError, Seq[CalibrationEquation]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one equation"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[CalibrationEquation]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc.flatMap(equations =>
          parseLine(filename, index + 1, line).map(equation => equations :+ equation)
        )
    }
end parse

/** Parse one `<test value>: <operand> ...` line, requiring at least two positive operands. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, CalibrationEquation] = line.split(":", -1).toSeq match
  case Seq(targetText, operandText) =>
    for
      testValue <- parsePositive(filename, lineNumber, "test value", targetText.trim)
      operands <- parseOperands(filename, lineNumber, operandText)
    yield CalibrationEquation(testValue, operands)
  case _ => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected '<test value>: <operand> <operand> ...'")
    )
end parseLine

/** Parse the whitespace-separated operands of one equation and require at least two of them. */
private def parseOperands(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Seq[Long]] =
  val tokens = text.trim.split("\\s+").filter(_.nonEmpty).toSeq
  tokens.zipWithIndex.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) {
    case (acc, (token, index)) => acc.flatMap(operands =>
        parsePositive(filename, lineNumber, s"operand ${index + 1}", token).map(operands :+ _)
      )
  }.flatMap { operands =>
    if operands.length < 2 then
      Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected at least two operands, found ${operands.length}",
      ))
    else Right(operands)
  }
end parseOperands

/** Parse one positive decimal integer; non-digits and out-of-range values are typed errors. */
private def parsePositive(
    filename: String,
    lineNumber: Int,
    field: String,
    text: String,
): Either[AocError, Long] =
  if text.nonEmpty && text.forall(_.isDigit) then
    text.toLongOption match
      case Some(value) if value > 0 => Right(value)
      case Some(_)                  =>
        Left(AocError.ParseError(filename, s"line $lineNumber: $field '$text' must be positive"))
      case None =>
        Left(AocError.ParseError(filename, s"line $lineNumber: $field '$text' is out of range"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid $field '$text'"))
end parsePositive
