package aoc2019.day02

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** Load and validate Day02 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
