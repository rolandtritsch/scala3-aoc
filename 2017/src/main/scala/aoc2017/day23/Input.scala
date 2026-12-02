package aoc2017.day23

import aoc2017.util.AocError

/** A coprocessor program: an ordered list of instructions. */
final case class Input(instructions: Vector[Instruction])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    lines.foldLeft[Either[AocError, Vector[Instruction]]](Right(Vector.empty)) { (acc, line) =>
      for
        instructions <- acc
        instruction <- Instruction.parse(filename, line)
      yield instructions :+ instruction
    }.map(Input.apply)
end parse
