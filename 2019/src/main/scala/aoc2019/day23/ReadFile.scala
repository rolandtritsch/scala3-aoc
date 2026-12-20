package aoc2019.day23

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

final case class Input(program: Memory)

def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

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
