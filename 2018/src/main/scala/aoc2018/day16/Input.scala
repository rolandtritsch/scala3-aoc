package aoc2018.day16

import aoc2018.util.AocError

/** The parsed puzzle input: every captured sample in the first section of the file. */
final case class Input(samples: Seq[Sample])

/** Parse the samples section of the input. Each sample is a `Before:` line, an instruction line,
  * and an `After:` line; the trailing test program is ignored for this part.
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toList
  samples(filename, lines, Vector.empty)

private def samples(
    filename: String,
    lines: List[String],
    acc: Vector[Sample],
): Either[AocError, Input] = lines match
  case beforeLine :: rest if beforeLine.startsWith("Before:") =>
    rest match
      case instructionLine :: afterLine :: tail if afterLine.startsWith("After:") =>
        for
          sample <- parseSample(filename, beforeLine, instructionLine, afterLine)
          result <- samples(filename, tail, acc :+ sample)
        yield result
      case _ => Left(AocError.ParseError(filename, s"sample missing trailing lines: $beforeLine"))
  case _ :: rest => samples(filename, rest, acc)
  case Nil       => Right(Input(acc))
end samples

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
      v1 <- intValue(filename, a)
      v2 <- intValue(filename, b)
      v3 <- intValue(filename, c)
    yield Instruction(opcode, v1, v2, v3)
  case _ => Left(AocError.ParseError(filename, s"expected four instruction values: $line"))
end parseInstruction

private def intValue(filename: String, raw: String): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"invalid integer: $raw"))
