package aoc2017.day14

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day14 input (a single key string). */
def readFile(filename: String): ZIO[Any, AocError, Key] = readResource(filename)(parse)

final case class Key(value: String)

def parse(filename: String, input: String): Either[AocError, Key] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected non-empty key string"))
  else Right(Key(trimmed))
