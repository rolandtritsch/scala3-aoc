package aoc2021.day05

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day05 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
