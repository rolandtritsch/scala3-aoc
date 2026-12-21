package aoc2022.day08

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate Day08 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Forest] = readResource(filename)(parse)
