package aoc2017.day05

import aoc2017.util.AocError

opaque type Offset = Int

object Offset:
  def apply(value: Int): Either[AocError, Offset] = Right(value)

  extension (o: Offset) def value: Int = o

final case class Input(offsets: Seq[Offset])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected non-empty offset sequence"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Offset]]](Right(Seq.empty)) {
      case (acc, (line, idx)) =>
        val trimmed = line.trim
        if trimmed.isEmpty then acc
        else
          for
            seq <- acc
            value <- trimmed.toIntOption.toRight(
              AocError.ParseError(filename, s"line ${idx + 1}: expected integer, got '$trimmed'")
            )
            offset <- Offset(value)
          yield seq :+ offset
    }.map(Input.apply)

end parse
