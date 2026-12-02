package aoc2018.day02

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day02 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
