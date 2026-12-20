package aoc2020.day14

import aoc2020.util.AocError

/** The validated docking initialization program, in execution order. */
final case class Input(instructions: Seq[Instruction])

/** Largest 36-bit unsigned value, the upper bound for both addresses and written values. */
private val MaxUnsigned36: Long = (1L << MaskWidth) - 1L

/** Parse the program's lines, ignoring blank lines and surrounding whitespace. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.map { case (rawLine, index) =>
    (rawLine.trim, index + 1)
  }.filter { case (line, _) => line.nonEmpty }.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    lines.foldLeft[Either[AocError, Seq[Instruction]]](Right(Seq.empty)) {
      case (result, (line, lineNumber)) =>
        for
          instructions <- result
          instruction <- parseInstruction(filename, line, lineNumber)
        yield instructions :+ instruction
    }.map(Input(_))
end parse

private def parseInstruction(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Instruction] =
  val separator = line.indexOf('=')
  if separator < 0 then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected '=', got \"$line\""))
  else
    val left = line.substring(0, separator).trim
    val right = line.substring(separator + 1).trim
    if left == "mask" then parseMask(filename, lineNumber, right).map(Instruction.SetMask.apply)
    else parseMemoryWrite(filename, lineNumber, left, right)
end parseInstruction

private def parseMask(filename: String, lineNumber: Int, text: String): Either[AocError, Mask] =
  val symbols = text.toSeq
  if symbols.length != MaskWidth then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: mask must have $MaskWidth bits, got ${symbols.length}",
    ))
  else
    symbols.foldLeft[Either[AocError, Seq[MaskBit]]](Right(Seq.empty)) { case (result, symbol) =>
      for
        bits <- result
        bit <- parseMaskBit(filename, lineNumber, symbol)
      yield bits :+ bit
    }.map(Mask(_))
end parseMask

private def parseMaskBit(
    filename: String,
    lineNumber: Int,
    symbol: Char,
): Either[AocError, MaskBit] = symbol match
  case '0'   => Right(MaskBit.Zero)
  case '1'   => Right(MaskBit.One)
  case 'X'   => Right(MaskBit.Floating)
  case other =>
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid mask character '$other'"))
end parseMaskBit

private def parseMemoryWrite(
    filename: String,
    lineNumber: Int,
    left: String,
    right: String,
): Either[AocError, Instruction] =
  if !left.startsWith("mem[") || !left.endsWith("]") then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected mask or mem[<address>], got \"$left\"")
    )
  else
    val addressText = left.substring("mem[".length, left.length - 1)
    for
      address <- parseUnsigned36(filename, lineNumber, "address", addressText)
      value <- parseUnsigned36(filename, lineNumber, "value", right)
    yield Instruction.Write(address, value)
end parseMemoryWrite

private def parseUnsigned36(
    filename: String,
    lineNumber: Int,
    label: String,
    text: String,
): Either[AocError, Long] =
  if text.isEmpty || !text.forall(symbol => symbol >= '0' && symbol <= '9') then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: $label must be an unsigned integer, got \"$text\"",
    ))
  else
    text.toLongOption match
      case None =>
        Left(AocError.ParseError(filename, s"line $lineNumber: $label is out of range: \"$text\""))
      case Some(number) if number > MaxUnsigned36 =>
        Left(
          AocError
            .ParseError(filename, s"line $lineNumber: $label must fit in 36 bits, got \"$text\"")
        )
      case Some(number) => Right(number)
end parseUnsigned36
