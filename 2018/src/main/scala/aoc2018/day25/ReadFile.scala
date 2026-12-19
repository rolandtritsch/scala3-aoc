package aoc2018.day25

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day25 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Point]] = readResource(filename)(parse)

def parse(filename: String, input: String): Either[AocError, Seq[Point]] =
  val points = input.linesIterator.zipWithIndex.toSeq
  if points.isEmpty then Left(AocError.ParseError(filename, "expected at least one point"))
  else
    points.foldLeft[Either[AocError, Seq[Point]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      for
        result <- acc
        point <- parsePoint(filename, line, index + 1)
      yield result :+ point
    }
end parse
