package aoc2017.day02

import aoc2017.util.AocError

final case class Input(rows: Seq[Row])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one row"))
  else
    lines.foldLeft[Either[AocError, Seq[Row]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      for
        rows <- acc
        row <- Row.parse(line, index + 1)
      yield rows :+ row
    }.map(Input.apply)
end parse
