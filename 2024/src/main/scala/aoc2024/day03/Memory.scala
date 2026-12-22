package aoc2024.day03

import aoc2024.util.AocError

/** Validated Day03 memory: recognised instructions in order, with corrupted noise removed. */
final case class Memory(instructions: Seq[Instruction])

/** Scan corrupted memory text, keeping only uncorrupted instructions. Every other character is
  * noise the program ignores, so it is skipped one position at a time; this lets a valid
  * instruction nested after a malformed `mul(` still be found.
  */
def parse(filename: String, input: String): Either[AocError, Memory] =
  if input.isEmpty then Left(AocError.ParseError(filename, "expected corrupted program memory"))
  else Right(Memory(scanInstructions(input, 0, Vector.empty)))

/** Collect instructions from `index` onward, advancing one character past any noise.
  *
  * Vector is used deliberately as the accumulator: append is effectively O(1), unlike Seq's.
  */
@scala.annotation.tailrec
private def scanInstructions(
    input: String,
    index: Int,
    acc: Vector[Instruction],
): Vector[Instruction] =
  if index >= input.length then acc.reverse
  else
    nextInstruction(input, index) match
      case Some((instruction, next)) => scanInstructions(input, next, instruction +: acc)
      case None                      => scanInstructions(input, index + 1, acc)
end scanInstructions

/** Recognise a `do()`, `don't()`, or `mul(...)` instruction starting at `index`, if any. */
private def nextInstruction(input: String, index: Int): Option[(Instruction, Int)] =
  if input.startsWith("do()", index) then Some((Instruction.Enable, index + 4))
  else if input.startsWith("don't()", index) then Some((Instruction.Disable, index + 7))
  else if input.startsWith("mul(", index) then parseMul(input, index)
  else None

/** Parse `mul(left,right)` starting at `start`, rejecting non 1-3 digit operands and bad syntax. */
private def parseMul(input: String, start: Int): Option[(Instruction.Mul, Int)] =
  val afterOpen = start + 4
  for
    (left, afterLeft) <- readNumber(input, afterOpen)
    comma <- charAt(input, afterLeft) if comma == ','
    (right, afterRight) <- readNumber(input, afterLeft + 1)
    close <- charAt(input, afterRight) if close == ')'
  yield (Instruction.Mul(left, right), afterRight + 1)
end parseMul

/** Read one to three decimal digits at `start`, returning the value and the index just past it. */
private def readNumber(input: String, start: Int): Option[(Int, Int)] =
  val limit = math.min(start + 3, input.length)
  val end = (start until limit).takeWhile(index => input.charAt(index).isDigit).lastOption
    .map(_ + 1).getOrElse(start)
  Option.unless(end == start)((input.substring(start, end).toInt, end))

/** Character at `index`, or `None` past the end of the input. */
private def charAt(input: String, index: Int): Option[Char] = Option
  .when(index < input.length)(input.charAt(index))
