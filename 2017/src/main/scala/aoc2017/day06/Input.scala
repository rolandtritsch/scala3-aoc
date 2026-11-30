package aoc2017.day06

import aoc2017.util.AocError

final case class Input(banks: Vector[Int])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one line"))
  else
    val parts = lines.head.split("\\s+").filter(_.nonEmpty)
    if parts.isEmpty then Left(AocError.ParseError(filename, "expected at least one bank"))
    else
      parts.foldLeft[Either[AocError, Vector[Int]]](Right(Vector.empty)) { (acc, part) =>
        for
          banks <- acc
          value <- part.toIntOption
            .toRight(AocError.ParseError(filename, s"invalid integer: $part"))
        yield banks :+ value
      }.map(Input.apply)
end parse
