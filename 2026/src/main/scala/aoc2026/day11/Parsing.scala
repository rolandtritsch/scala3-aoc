package aoc2026.day11

import aoc2026.util.AocError

/** Parse the logistics software, ignoring blank lines. */
def parse(filename: String, input: String): Either[AocError, Software] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  lines.foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) {
    case (acc, (line, lineNumber)) => acc
        .flatMap(instructions => parseLine(filename, line, lineNumber).map(instructions :+ _))
  }.flatMap { instructions =>
    if instructions.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one instruction"))
    else Right(Software(instructions))
  }
end parse

/** Parse one non-blank instruction line, splitting off an optional trailing condition. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] =
  val tokens = line.split("\\s+").toSeq
  val (core, conditionTokens) = tokens.span(_ != "if")
  for
    condition <- parseCondition(filename, line, lineNumber, conditionTokens)
    instruction <- parseOperation(filename, line, lineNumber, core, condition)
  yield instruction
end parseLine

/** Parse the optional `if acc < Y` / `if acc > Y` suffix. */
private def parseCondition(
    filename: String,
    line: String,
    lineNumber: Int,
    tokens: Seq[String],
): Either[AocError, Option[Condition]] = tokens match
  case Seq()                        => Right(None)
  case Seq("if", "acc", "<", limit) => parseSignedLong(filename, lineNumber, limit)
      .map(value => Some(Condition.LessThan(value)))
  case Seq("if", "acc", ">", limit) => parseSignedLong(filename, lineNumber, limit)
      .map(value => Some(Condition.GreaterThan(value)))
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unexpected condition in '$line'"))
end parseCondition

/** Parse the instruction part before any condition. */
private def parseOperation(
    filename: String,
    line: String,
    lineNumber: Int,
    tokens: Seq[String],
    condition: Option[Condition],
): Either[AocError, Instruction] = tokens match
  case Seq("acc", "=", "acc", "+", amount) => parseSignedLong(filename, lineNumber, amount)
      .map(value => Instruction.Add(value, condition))
  case Seq("acc", "=", value, "-", "acc") => parseSignedLong(filename, lineNumber, value)
      .map(amount => Instruction.SubtractFrom(amount, condition))
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: unexpected instruction '$line'"))
end parseOperation

/** Parse a decimal integer with an optional leading sign. */
private def parseSignedLong(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Long] =
  val unsigned = if token.startsWith("+") || token.startsWith("-") then token.drop(1) else token
  if unsigned.nonEmpty && unsigned.forall(_.isDigit) then
    token.toLongOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
end parseSignedLong
