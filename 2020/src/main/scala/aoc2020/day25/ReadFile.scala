package aoc2020.day25

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load and validate Day25 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
