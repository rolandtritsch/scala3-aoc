package aoc2019.day09

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** The parsed input for Day 09: the initial Intcode program. */
final case class Input(program: Memory)

/** Load and validate Day09 input. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

/** Parse a comma-separated string of integers into the program memory (using Long for large
  * numbers).
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    trimmed.split(",").zipWithIndex.foldLeft[Either[AocError, List[Long]]](Right(List.empty)):
      case (result, (token, index)) =>
        for
          values <- result
          value <- token.toLongOption
            .toRight(AocError.ParseError(filename, s"token $index: not a valid integer: $token"))
        yield value :: values
    .map(values => Input(Memory(values.reverse*)))
end parse
