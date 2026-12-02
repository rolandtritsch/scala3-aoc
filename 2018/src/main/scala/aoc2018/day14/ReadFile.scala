package aoc2018.day14

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day14 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
