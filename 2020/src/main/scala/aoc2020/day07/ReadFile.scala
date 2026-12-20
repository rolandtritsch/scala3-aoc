package aoc2020.day07

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load, parse, and validate Day07 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] =
  readResource(filename)((file, text) => parse(file, text).flatMap(input => validate(file, input)))
