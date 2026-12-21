package aoc2022.day05

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate Day05 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
