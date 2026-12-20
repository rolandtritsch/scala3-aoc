package aoc2020.day23

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load and validate Day23 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
