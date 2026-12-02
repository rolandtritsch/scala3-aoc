package aoc2018.day16

import aoc2018.util.AocError

/** The parsed puzzle input: every captured sample in the first section and the test program in the
  * second section.
  */
final case class Input(samples: Seq[Sample], program: Seq[Instruction])

/** Parse the full input: the samples section (`Before:` line, instruction, `After:` line, each
  * group separated by blank lines) followed by the test program of plain instruction lines.
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  parseLines(filename, lines, 0, Vector.empty, Vector.empty)

private def parseLines(
    filename: String,
    lines: Vector[String],
    index: Int,
    samples: Vector[Sample],
    program: Vector[Instruction],
): Either[AocError, Input] =
  if index >= lines.length then Right(Input(samples, program))
  else if lines(index).startsWith("Before:") then
    if index + 2 >= lines.length then
      Left(AocError.ParseError(filename, s"sample missing trailing lines: ${lines(index)}"))
    else if !lines(index + 2).startsWith("After:") then
      Left(AocError.ParseError(filename, s"sample missing After: line: ${lines(index)}"))
    else
      for
        sample <- parseSample(filename, lines(index), lines(index + 1), lines(index + 2))
        result <- parseLines(filename, lines, index + 3, samples :+ sample, program)
      yield result
    end if
  else
    for
      instruction <- parseInstruction(filename, lines(index))
      result <- parseLines(filename, lines, index + 1, samples, program :+ instruction)
    yield result
  end if
end parseLines

private def parseSample(
    filename: String,
    beforeLine: String,
    instructionLine: String,
    afterLine: String,
): Either[AocError, Sample] =
  for
    before <- parseRegisters(filename, beforeLine)
    instruction <- parseInstruction(filename, instructionLine)
    after <- parseRegisters(filename, afterLine)
  yield Sample(before, instruction, after)
end parseSample

private def parseRegisters(filename: String, line: String): Either[AocError, Registers] =
  val open = line.indexOf('[')
  val close = line.lastIndexOf(']')
  if open < 0 || close < open then
    Left(AocError.ParseError(filename, s"expected bracketed register list: $line"))
  else
    line.substring(open + 1, close).split(',').map(_.trim).toList match
      case r0 :: r1 :: r2 :: r3 :: Nil =>
        for
          v0 <- intValue(filename, r0)
          v1 <- intValue(filename, r1)
          v2 <- intValue(filename, r2)
          v3 <- intValue(filename, r3)
        yield Registers(Vector(v0, v1, v2, v3))
      case _ => Left(AocError.ParseError(filename, s"expected four registers: $line"))
end parseRegisters

private def parseInstruction(filename: String, line: String): Either[AocError, Instruction] = line
  .split("\\s+").toList match
  case op :: a :: b :: c :: Nil =>
    for
      opcode <- intValue(filename, op)
      _ <- opcodeInRange(filename, opcode)
      v1 <- intValue(filename, a)
      v2 <- intValue(filename, b)
      v3 <- intValue(filename, c)
    yield Instruction(opcode, v1, v2, v3)
  case _ => Left(AocError.ParseError(filename, s"expected four instruction values: $line"))
end parseInstruction

private def opcodeInRange(filename: String, opcode: Int): Either[AocError, Unit] =
  if opcode >= 0 && opcode < Opcode.values.length then Right(())
  else Left(AocError.ParseError(filename, s"opcode out of range: $opcode"))

private def intValue(filename: String, raw: String): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"invalid integer: $raw"))
