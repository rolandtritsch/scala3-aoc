package aoc2022.day20

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate Day20 encrypted coordinates for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
