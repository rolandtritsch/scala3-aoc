package aoc2022.day25

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day25 SNAFU numbers for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
