package aoc2017.day19

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day19 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
