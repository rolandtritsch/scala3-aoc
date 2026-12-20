package aoc2020.day08

import aoc2020.util.AocError

/** Parse every line as an operation and a signed integer argument; at least one instruction is
  * required.
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val parsed = input.linesIterator.zipWithIndex
    .foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) {
      case (result, (rawLine, index)) =>
        val lineNumber = index + 1
        for
          instructions <- result
          instruction <- parseInstruction(filename, rawLine.trim, lineNumber)
        yield instructions :+ instruction
    }
  parsed.flatMap { instructions =>
    if instructions.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one instruction"))
    else Right(Input(instructions))
  }
end parse

private def parseInstruction(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else
    line.split("\\s+").toSeq match
      case Seq(operationText, argumentText) =>
        for
          operation <- parseOperation(filename, operationText, lineNumber)
          argument <- parseArgument(filename, argumentText, lineNumber)
        yield Instruction(operation, argument)
      case _ => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: expected an operation and an argument, got \"$line\"",
        ))
end parseInstruction

private def parseOperation(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, Operation] = text match
  case "acc" => Right(Operation.Acc)
  case "jmp" => Right(Operation.Jmp)
  case "nop" => Right(Operation.Nop)
  case other =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unknown operation \"$other\""))
end parseOperation

private def parseArgument(filename: String, text: String, lineNumber: Int): Either[AocError, Int] =
  val hasSignedDigits = text.length >= 2 && (text.charAt(0) == '+' || text.charAt(0) == '-') &&
    text.substring(1).forall(isAsciiDigit)
  if !hasSignedDigits then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a signed integer argument, got \"$text\"",
    ))
  else
    text.toIntOption.toRight(
      AocError.ParseError(filename, s"line $lineNumber: argument is out of range: \"$text\"")
    )
end parseArgument

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'
