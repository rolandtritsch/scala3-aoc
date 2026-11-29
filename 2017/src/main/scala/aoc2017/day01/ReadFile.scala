package aoc2017.day01

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day01 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
