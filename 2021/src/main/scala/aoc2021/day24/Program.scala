package aoc2021.day24

import scala.annotation.tailrec

import aoc2021.util.AocError

/** A validated ALU program, split into one block per `inp` instruction.
  *
  * The number of blocks is the number of digits a model number must supply.
  */
final case class Program(blocks: Seq[Block])
end Program

private val regNames: Map[String, Reg] = Map("w" -> Reg.W, "x" -> Reg.X, "y" -> Reg.Y, "z" -> Reg.Z)

/** Parse every instruction of an ALU program and group them into one block per `inp`.
  *
  * The program must not run anything before the first `inp`, and inside a block every register a
  * later instruction reads must have been written by that block (or be `z`, which carries over from
  * the previous block). Those assumptions are what lets the block analysis treat each block as an
  * effect on `z` alone.
  */
def parse(filename: String, input: String): Either[AocError, Program] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Instr]]](Right(Vector.empty)) {
      case (result, (line, index)) =>
        for
          instructions <- result
          instruction <- parseInstr(filename, line, index + 1)
        yield instructions :+ instruction
    }.flatMap(instructions => toProgram(filename, instructions))
end parse

private def toProgram(filename: String, instructions: Seq[Instr]): Either[AocError, Program] =
  if !instructions.exists(isInput) then
    Left(AocError.ParseError(filename, "expected at least one 'inp' instruction"))
  else if instructions.headOption.exists(instr => !isInput(instr)) then
    Left(AocError.ParseError(filename, "instructions before the first 'inp' have no digit to read"))
  else Right(Program(splitBlocks(instructions)))
end toProgram

private def isInput(instr: Instr): Boolean = instr match
  case Instr.Input(_) => true
  case _              => false

/** Split a straight-line program at every `inp`, which always starts a new block. */
private def splitBlocks(instructions: Seq[Instr]): Seq[Block] =
  @tailrec
  def loop(remaining: Seq[Instr], blocks: Seq[Block]): Seq[Block] =
    if remaining.isEmpty then blocks
    else
      val nextStart = remaining.indexWhere(isInput, 1)
      val (current, rest) =
        if nextStart < 0 then (remaining, Seq.empty) else remaining.splitAt(nextStart)
      loop(rest, blocks :+ Block(current))
  end loop
  loop(instructions, Vector.empty)
end splitBlocks

private def parseInstr(filename: String, line: String, lineNumber: Int): Either[AocError, Instr] =
  line.split("\\s+").toList match
    case "inp" :: targetText :: Nil => parseReg(filename, lineNumber, targetText)
        .map(Instr.Input.apply)
    case opText :: targetText :: operandText :: Nil =>
      for
        target <- parseReg(filename, lineNumber, targetText)
        operand <- parseOperand(filename, lineNumber, operandText)
        instr <- parseBinary(filename, lineNumber, opText, target, operand)
      yield instr
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected an ALU instruction like 'add x 1', found '$line'",
      ))
end parseInstr

private def parseBinary(
    filename: String,
    lineNumber: Int,
    opText: String,
    target: Reg,
    operand: Operand,
): Either[AocError, Instr] = opText match
  case "add" => Right(Instr.Add(target, operand))
  case "mul" => Right(Instr.Mul(target, operand))
  case "div" => Right(Instr.Div(target, operand))
  case "mod" => Right(Instr.Mod(target, operand))
  case "eql" => Right(Instr.Eql(target, operand))
  case other =>
    Left(AocError.ParseError(filename, s"line $lineNumber: unknown instruction '$other'"))
end parseBinary

private def parseReg(filename: String, lineNumber: Int, text: String): Either[AocError, Reg] =
  regNames.get(text).toRight(
    AocError.ParseError(filename, s"line $lineNumber: expected one of w, x, y, z, found '$text'")
  )

private def parseOperand(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Operand] = regNames.get(text) match
  case Some(reg) => Right(Operand.Variable(reg))
  case None      => text.toLongOption match
      case Some(value) => Right(Operand.Literal(value))
      case None        => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: expected a register or an integer, found '$text'",
        ))
end parseOperand
