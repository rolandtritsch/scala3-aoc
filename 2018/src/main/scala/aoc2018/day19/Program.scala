package aoc2018.day19

import aoc2018.util.AocError

/** The parsed program: the instruction-pointer binding and the instruction sequence. */
final case class Program(ipBinding: Int, instructions: Vector[Instruction])

/** The number of registers available on the Day 19 device. */
val RegisterCount: Int = 6

/** Parse the program text: an `#ip` binding line followed by opcode instruction lines. */
def parse(filename: String, input: String): Either[AocError, Program] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  lines.headOption match
    case None              => Left(AocError.ParseError(filename, "missing #ip binding declaration"))
    case Some(bindingLine) =>
      for
        binding <- parseBinding(filename, bindingLine)
        instructions <- parseInstructions(filename, lines)
      yield Program(binding, instructions)
end parse

private def parseBinding(filename: String, line: String): Either[AocError, Int] =
  line.split("\\s+").toList match
    case "#ip" :: raw :: Nil =>
      for
        register <- parseInt(filename, raw, 1)
        _ <- registerInRange(filename, register, 1)
      yield register
    case _ => Left(AocError.ParseError(filename, s"expected an #ip binding: $line"))
end parseBinding

private def parseInstructions(
    filename: String,
    lines: Vector[String],
): Either[AocError, Vector[Instruction]] = lines.drop(1).zipWithIndex
  .foldLeft[Either[AocError, Vector[Instruction]]](Right(Vector.empty)) { (acc, lineAndOffset) =>
    val (line, offset) = lineAndOffset
    for
      instructions <- acc
      instruction <- parseInstruction(filename, line, offset + 2)
    yield instructions :+ instruction
  }
end parseInstructions

private def parseInstruction(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] = line.split("\\s+").toList match
  case name :: aRaw :: bRaw :: cRaw :: Nil =>
    for
      opcode <- opcodeFrom(name)
        .toRight(AocError.ParseError(filename, s"line $lineNumber: unrecognized opcode: $name"))
      a <- parseInt(filename, aRaw, lineNumber)
      b <- parseInt(filename, bRaw, lineNumber)
      c <- parseInt(filename, cRaw, lineNumber)
      _ <- registerInRange(filename, c, lineNumber)
      _ <- operandInRange(filename, a, lineNumber, aIsRegister(opcode))
      _ <- operandInRange(filename, b, lineNumber, bIsRegister(opcode))
    yield Instruction(opcode, a, b, c)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected an opcode and three operands"))
end parseInstruction

private def operandInRange(
    filename: String,
    value: Int,
    lineNumber: Int,
    isRegister: Boolean,
): Either[AocError, Unit] =
  if isRegister then registerInRange(filename, value, lineNumber) else Right(())
end operandInRange

private def registerInRange(filename: String, value: Int, lineNumber: Int): Either[AocError, Unit] =
  if value >= 0 && value < RegisterCount then Right(())
  else Left(AocError.ParseError(filename, s"line $lineNumber: register out of range: $value"))

private def parseInt(filename: String, raw: String, lineNumber: Int): Either[AocError, Int] = raw
  .toIntOption.toRight(AocError.ParseError(filename, s"line $lineNumber: invalid integer: $raw"))
