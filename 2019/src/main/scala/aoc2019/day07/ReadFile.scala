package aoc2019.day07

import aoc2019.day05.Memory
import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** The parsed input for Day 07: the initial Intcode program. */
final case class Input(program: Memory)

/** Load and validate Day07 input. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

/** Parse a comma-separated string of integers into the program memory. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    trimmed.split(",").zipWithIndex.foldLeft[Either[AocError, List[Int]]](Right(List.empty)):
      case (result, (token, index)) =>
        for
          values <- result
          value <- token.toIntOption
            .toRight(AocError.ParseError(filename, s"token $index: not a valid integer: $token"))
        yield value :: values
    .map(values => Input(Memory(values.reverse*)))
end parse
