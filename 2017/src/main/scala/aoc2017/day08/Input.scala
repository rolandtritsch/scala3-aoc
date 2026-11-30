package aoc2017.day08

import aoc2017.util.AocError

final case class Input(instructions: Vector[Instruction])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one line"))
  else
    lines.foldLeft[Either[AocError, Vector[Instruction]]](Right(Vector.empty)) { (acc, line) =>
      for
        instructions <- acc
        instruction <- Instruction.parse(filename, line)
      yield instructions :+ instruction
    }.map(Input.apply)
end parse
