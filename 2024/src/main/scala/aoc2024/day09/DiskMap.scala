package aoc2024.day09

import aoc2024.util.AocError

/** Validated dense disk map: alternating file and free spans, starting with a file. */
final case class DiskMap(segments: Seq[Segment])

/** Parse the single-line dense disk map into alternating file and free spans. */
def parse(filename: String, input: String): Either[AocError, DiskMap] =
  input.linesIterator.toSeq match
    case Nil       => Left(AocError.ParseError(filename, "expected a disk map line"))
    case Seq(line) => line.zipWithIndex.foldLeft[Either[AocError, Seq[Segment]]](Right(Seq.empty)) {
        case (acc, (char, index)) => acc.flatMap { segments =>
            if char < '0' || char > '9' then
              Left(AocError.ParseError(
                filename,
                s"line 1: invalid disk digit '$char' at column ${index + 1}",
              ))
            else
              val length = char.asDigit
              val segment =
                if index % 2 == 0 then Segment.FileSpan(index / 2, length)
                else Segment.FreeSpan(length)
              Right(segments :+ segment)
          }
      }.map(DiskMap.apply)
    case _ => Left(AocError.ParseError(filename, "line 1: expected a single disk map line"))
end parse
