package aoc2017.day11

final case class Input(steps: Seq[Direction])

def parse(filename: String, input: String): Either[aoc2017.util.AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then
    Left(aoc2017.util.AocError.ParseError(filename, "expected non-empty direction sequence"))
  else
    trimmed.split(",").toSeq
      .foldLeft[Either[aoc2017.util.AocError, Seq[Direction]]](Right(Seq.empty)) { (acc, part) =>
        for
          seq <- acc
          dir <- Direction.fromString(part)
        yield seq :+ dir
      }.map(Input.apply)

end parse
