package aoc2020.day19

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load and validate Day19 rules and messages for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
