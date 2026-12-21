package aoc2021.day01

import aoc2021.util.AocError

/** The validated sequence of sea-floor depth measurements. */
final case class Input(measurements: Seq[Depth])
end Input

/** Parse one integer depth measurement per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one depth measurement"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Depth]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          depths <- result
          depth <- parseDepth(line.trim).toRight(
            AocError
              .ParseError(filename, s"line ${index + 1}: expected an integer depth, found '$line'")
          )
        yield depths :+ depth
    }.map(Input(_))
end parse
