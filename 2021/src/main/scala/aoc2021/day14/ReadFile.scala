package aoc2021.day14

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day14 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
