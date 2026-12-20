package aoc2019.day16

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** The signal is a sequence of single digits (0-9). */
type Input = Vector[Int]

/** Load and validate Day16 input. */
def readFile(filename: String): ZIO[Any, AocError, Input] =
  readResource(filename)(parse)

/** Parse a single line of digits into a Vector[Int]. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then
    Left(AocError.ParseError(filename, "empty input"))
  else
    val digits = trimmed.toVector.map: ch =>
      if ch >= '0' && ch <= '9' then Right(ch - '0')
      else Left(AocError.ParseError(filename, s"invalid character '$ch'"))
    val (errors, values) = digits.partitionMap(identity)
    if errors.nonEmpty then Left(errors.head)
    else Right(values)
end parse