package aoc2017.day10

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day10 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

/** Load raw input string for Part 2 (Knot Hash uses ASCII of entire input). */
def readRawFile(filename: String): ZIO[Any, AocError, String] =
  readResource(filename)((_, s) => Right(s.trim))
