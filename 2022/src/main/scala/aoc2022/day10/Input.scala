package aoc2022.day10

import aoc2022.util.AocError

/** The validated CPU program, one instruction per entry. */
final case class Input(instructions: Seq[Instruction])
end Input

/** Parse one instruction per non-blank line, rejecting unknown opcodes and malformed values. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          instructions <- result
          instruction <- parseInstruction(filename, line, index + 1)
        yield instructions :+ instruction
    }.map(Input(_))
end parse

private def parseInstruction(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] = line.split("\\s+").toSeq match
  case Seq("noop")            => Right(Instruction.Noop)
  case Seq("addx", valueText) => parseValue(filename, lineNumber, valueText)
      .map(Instruction.Addx(_))
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unsupported instruction '$line'"))
end parseInstruction

private def parseValue(filename: String, lineNumber: Int, raw: String): Either[AocError, Int] =
  if raw.matches("-?[0-9]+") then
    raw.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: addx value out of range '$raw'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid addx value '$raw'"))
