package aoc2020.day12

import aoc2020.util.AocError

/** All validated navigation instructions read from the input. */
final case class Input(actions: Seq[Action])

/** Parse every trimmed line as one instruction letter followed by a non-negative integer. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Action]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          actions <- result
          action <- parseAction(filename, line, index + 1)
        yield actions :+ action
    }.map(Input.apply)
end parse

private def parseAction(filename: String, line: String, lineNumber: Int): Either[AocError, Action] =
  val trimmed = line.trim
  if trimmed.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: empty instruction"))
  else
    val kind = trimmed.charAt(0)
    val valueText = trimmed.drop(1)
    if valueText.isEmpty || !valueText.forall(isAsciiDigit) then
      Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected a letter followed by a non-negative integer, got \"$trimmed\"",
      ))
    else
      valueText.toIntOption match
        case None => Left(
            AocError.ParseError(filename, s"line $lineNumber: value is out of range: \"$trimmed\"")
          )
        case Some(v) => parseKind(filename, kind, v, lineNumber, trimmed)
end parseAction

private def parseKind(
    filename: String,
    kind: Char,
    value: Int,
    lineNumber: Int,
    trimmed: String,
): Either[AocError, Action] = kind match
  case 'N' => Right(Action.North(value))
  case 'S' => Right(Action.South(value))
  case 'E' => Right(Action.East(value))
  case 'W' => Right(Action.West(value))
  case 'F' => Right(Action.Forward(value))
  case 'L' => validateTurn(filename, lineNumber, value, trimmed).map(Action.TurnLeft.apply)
  case 'R' => validateTurn(filename, lineNumber, value, trimmed).map(Action.TurnRight.apply)
  case _   =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unknown action '$kind' in \"$trimmed\""))
end parseKind

private def validateTurn(
    filename: String,
    lineNumber: Int,
    degrees: Int,
    trimmed: String,
): Either[AocError, Int] =
  if degrees % 90 == 0 then Right(degrees)
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: turn degrees must be a multiple of 90, got \"$trimmed\"",
    ))
end validateTurn

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'
